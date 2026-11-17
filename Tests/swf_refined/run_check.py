"""Two-mesh SWF-GWF area check. Not part of VerificationFolder.List.

Coarse: one square, two triangles, nodal control volumes.
Fine: the same square split at 50 m. Overlaps must recover each cell area.
A second build without ``swf mesh from gb`` must keep IFGWNO = the cell index.
usgs_1 must read the refined connection list and finish a one-step budget.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import sys
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parent
MUT_EXE = Path(os.environ.get("USERBIN", "")) / "mut.exe"
USGS_EXE = Path(os.environ.get("USERBIN", "")) / "USGS_1.exe"
if not MUT_EXE.is_file():
    MUT_EXE = Path(r"c:\_repo\GrdBldr\MUT_Source\x64\Release\Modflow-User-Tools.exe")
if not USGS_EXE.is_file():
    USGS_EXE = Path(r"c:\_repo\Sorab\USG-Beta\MF2K5_USGs_1\USGs_1\USGs_1\x64\Release\USGS_1.exe")


def write_gb(prefix: Path, xy: np.ndarray, tris: np.ndarray) -> None:
    prefix.parent.mkdir(parents=True, exist_ok=True)

    def record(handle, data: bytes) -> None:
        marker = struct.pack("<i", len(data))
        handle.write(marker + data + marker)

    prefix.with_name(prefix.name + ".grd").write_text(
        f"{prefix.name}\n{len(xy)} nodes, {len(tris)} triangles\n",
        encoding="utf-8",
    )
    with open(prefix.with_name(prefix.name + ".xyc"), "wb") as f:
        record(f, struct.pack("<i", len(xy)))
        record(f, np.ascontiguousarray(xy, dtype="<f8").tobytes())
    with open(prefix.with_name(prefix.name + ".in3"), "wb") as f:
        record(f, struct.pack("<i", len(tris)))
        record(f, np.ascontiguousarray(tris + 1, dtype="<i4").tobytes())
    with open(prefix.with_name(prefix.name + ".ean"), "wb") as f:
        record(f, np.ones(len(tris), dtype="<i4").tobytes())


def square_meshes():
    coarse_xy = np.array([[0.0, 0.0], [100.0, 0.0], [100.0, 100.0], [0.0, 100.0]])
    coarse_tris = np.array([[0, 1, 2], [0, 2, 3]], dtype=np.int64)
    xs = [0.0, 50.0, 100.0]
    fine_xy = np.array([(x, y) for y in xs for x in xs], dtype=float)

    def nid(i, j):
        return j * 3 + i

    fine_tris = []
    for j in range(2):
        for i in range(2):
            a, b, c, d = nid(i, j), nid(i + 1, j), nid(i + 1, j + 1), nid(i, j + 1)
            fine_tris += [[a, b, c], [a, c, d]]
    return coarse_xy, coarse_tris, fine_xy, np.array(fine_tris, dtype=np.int64)


BUILD = """\
build modflow usg

    nodal control volumes
    2d mesh from gb
    {coarse}

    generate swf domain
{swf_mesh}        top elevation
            elevation constant
            10.0
        end top elevation
    end generate swf domain

    generate layered gwf domain
        top elevation
            elevation constant
            10.0
        end top elevation
        new layer
            layer name
            Top layer
            uniform sublayering
            1
            elevation constant
            0.0
        end new layer
    end generate layered gwf domain

    gwf materials database
    GWF.csv
    active domain
    gwf
        choose all cells
        chosen cells use gwf material number
        4
        gwf initial head
        9.0

    swf materials database
    SWF.csv
    active domain
    swf
        choose all zones
        chosen zones use swf material number
        2
        choose all cells
        swf initial depth
        0.1

    stress period
        type
        TR
        duration
        0.001
        deltat
        0.001
        tminat
        0.001
        tmaxat
        0.001
        tadjat
        1.1
        tcutat
        2.0
    end stress period

    generate output control file
      0.001
    end generate output control file

    sms database
    SMS.csv
    sms parameter set number
    1

end build modflow usg
"""


def write_case(folder: Path, refined: bool) -> None:
    if folder.exists():
        shutil.rmtree(folder)
    folder.mkdir(parents=True)
    cxy, ctris, fxy, ftris = square_meshes()
    write_gb(folder / "coarse", cxy, ctris)
    swf_mesh = ""
    if refined:
        write_gb(folder / "fine", fxy, ftris)
        swf_mesh = "    swf mesh from gb\n    fine\n"
    (folder / "_build.mut").write_text(BUILD.format(coarse="coarse", swf_mesh=swf_mesh), encoding="utf-8")


def run_mut(folder: Path) -> None:
    proc = subprocess.run(
        [str(MUT_EXE), "_build"],
        cwd=folder,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    log = folder / "mut_console.txt"
    log.write_text((proc.stdout or "") + "\n" + (proc.stderr or ""), encoding="utf-8")
    if proc.returncode != 0 or not (folder / "Modflow.swf").is_file():
        tail = (proc.stdout or "")[-2000:]
        raise RuntimeError(f"mut failed in {folder.name} (exit {proc.returncode})\n{tail}")


def _floats(line: str) -> list[float]:
    out = []
    for tok in line.split():
        try:
            out.append(float(tok))
        except ValueError:
            continue
    return out


def parse_swf(path: Path) -> dict:
    lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
    n_swf = n_conn = None
    farea: dict[int, float] = {}
    links = []
    mode = None
    for line in lines:
        if line.startswith("#1."):
            mode = "header"
            continue
        if line.startswith("#    IFNO    IFTYP"):
            mode = "farea"
            continue
        if line.startswith("#    IFNO   IFGWNO"):
            mode = "link"
            continue
        if line.startswith("#") or line.startswith("INTERNAL"):
            mode = None
            continue
        if mode == "header" and n_swf is None:
            nums = [int(tok) for tok in line.split() if tok.lstrip("-").isdigit()]
            if len(nums) >= 3:
                n_swf, n_conn = nums[0], nums[2]
            mode = None
        elif mode == "farea":
            nums = line.split()
            if len(nums) >= 4:
                farea[int(nums[0])] = float(nums[2])
        elif mode == "link":
            nums = line.split()
            if len(nums) >= 5:
                links.append((int(nums[0]), int(nums[1]), float(nums[4])))
    if n_swf is None or not links:
        raise RuntimeError(f"Could not parse {path}")
    return {"n_swf": n_swf, "n_conn": n_conn, "farea": farea, "links": links}


def parse_gwf_area(path: Path) -> list[float]:
    lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
    for i, line in enumerate(lines):
        if "Horizontal Area Layer" in line and i + 1 < len(lines):
            vals = _floats(lines[i + 1])
            if vals:
                return vals
    raise RuntimeError(f"No horizontal area in {path}")


def check_refined(folder: Path) -> None:
    swf = parse_swf(folder / "Modflow.swf")
    gwf_area = parse_gwf_area(folder / "Modflow.dis")
    if swf["n_conn"] != len(swf["links"]):
        raise RuntimeError(f"NSWFGWC {swf['n_conn']} != {len(swf['links'])} links")
    if swf["n_conn"] <= swf["n_swf"]:
        raise RuntimeError(f"expected partial links, NSWFGWC={swf['n_conn']} nCells={swf['n_swf']}")
    by_swf: dict[int, float] = {}
    by_gwf: dict[int, float] = {}
    partial = False
    for ifno, igwf, area in swf["links"]:
        by_swf[ifno] = by_swf.get(ifno, 0.0) + area
        by_gwf[igwf] = by_gwf.get(igwf, 0.0) + area
        if area < 0.99 * swf["farea"][ifno]:
            partial = True
    if not partial:
        raise RuntimeError("no partial SGCAREA")
    for ifno, total in by_swf.items():
        own = swf["farea"][ifno]
        if abs(total - own) > 0.01 * own:
            raise RuntimeError(f"SWF cell {ifno} overlap {total} != area {own}")
    if len(by_gwf) != len(gwf_area):
        raise RuntimeError(f"GWF cells linked {len(by_gwf)} != areas {len(gwf_area)}")
    for igwf, total in by_gwf.items():
        own = gwf_area[igwf - 1]
        if total <= 1.0e-6 or abs(total - own) > 0.01 * own:
            raise RuntimeError(f"GWF cell {igwf} overlap {total} != area {own}")
    print(f"refined: {swf['n_swf']} SWF cells, {swf['n_conn']} links, areas match")


def check_matched(folder: Path) -> None:
    swf = parse_swf(folder / "Modflow.swf")
    if swf["n_conn"] != swf["n_swf"]:
        raise RuntimeError(f"matched NSWFGWC {swf['n_conn']} != nCells {swf['n_swf']}")
    for ifno, igwf, area in swf["links"]:
        if ifno != igwf:
            raise RuntimeError(f"matched IFGWNO {igwf} != IFNO {ifno}")
        if abs(area - swf["farea"][ifno]) > 1.0e-4 * swf["farea"][ifno]:
            raise RuntimeError(f"matched SGCAREA {area} != area {swf['farea'][ifno]}")
    print(f"matched: {swf['n_swf']} cells, IFGWNO = cell index")


def run_usgs(folder: Path) -> None:
    proc = subprocess.run(
        [str(USGS_EXE), "Modflow.nam"],
        cwd=folder,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    (folder / "usgs_console.txt").write_text((proc.stdout or "") + "\n" + (proc.stderr or ""), encoding="utf-8")
    listing = ""
    for name in ("Modflow.lst", "Modflow.LST"):
        path = folder / name
        if path.is_file():
            listing = path.read_text(encoding="utf-8", errors="replace")
            break
    if "SWF-GWF area warnings" in listing or "duplicate connection ignored" in listing:
        raise RuntimeError("usgs reported an area or duplicate problem")
    if "VOLUMETRIC BUDGET" not in listing.upper() and "VOLUMETRIC BUDGET" not in (proc.stdout or "").upper():
        tail = listing[-1500:] if listing else (proc.stdout or "")[-1500:]
        raise RuntimeError(f"usgs did not form a budget (exit {proc.returncode})\n{tail}")
    print(f"usgs_1 read {folder.name} and wrote a volumetric budget")


def main() -> int:
    if not MUT_EXE.is_file():
        print(f"mut.exe not found ({MUT_EXE})", file=sys.stderr)
        return 1
    if not USGS_EXE.is_file():
        print(f"USGS_1.exe not found ({USGS_EXE})", file=sys.stderr)
        return 1
    refined = ROOT / "refined"
    matched = ROOT / "matched"
    write_case(refined, True)
    write_case(matched, False)
    run_mut(refined)
    run_mut(matched)
    check_refined(refined)
    check_matched(matched)
    run_usgs(refined)
    print("swf_refined check passed")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except Exception as exc:
        print(f"FAILED: {exc}", file=sys.stderr)
        raise SystemExit(1)
