"""Repair non-manifold / same-side triangles in an SWF GridBuilder mesh."""
from __future__ import annotations

import struct
import sys
import types
from pathlib import Path
from unittest.mock import MagicMock

import numpy as np

if "osgeo" not in sys.modules:
    osgeo = types.ModuleType("osgeo")
    osgeo.osr = MagicMock()
    osgeo.ogr = MagicMock()
    osgeo.gdal = MagicMock()
    sys.modules["osgeo"] = osgeo
    sys.modules["osgeo.osr"] = osgeo.osr
    sys.modules["osgeo.ogr"] = osgeo.ogr
    sys.modules["osgeo.gdal"] = osgeo.gdal

sys.path.insert(0, str(Path(__file__).resolve().parent / "qgis_mut_builder"))

from core.mesh import Mesh, read_gridbuilder, write_gridbuilder  # noqa: E402
from core.swf_refine import _AdjMesh, _compact  # noqa: E402


def _verify(xy: np.ndarray, tris: np.ndarray) -> tuple[int, int]:
    from collections import defaultdict

    edges: dict[tuple[int, int], list[int]] = defaultdict(list)
    for ti, t in enumerate(tris):
        for a, b in ((t[0], t[1]), (t[1], t[2]), (t[2], t[0])):
            e = (int(a), int(b)) if a < b else (int(b), int(a))
            edges[e].append(ti)

    def orient(a, b, c):
        return (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0])

    nm = sum(1 for v in edges.values() if len(v) > 2)
    same = 0
    for e, vs in edges.items():
        if len(vs) != 2:
            continue
        n1, n2 = e

        def third(ti):
            return int([v for v in tris[ti] if int(v) not in e][0])

        s0 = orient(xy[n1], xy[n2], xy[third(vs[0])])
        s1 = orient(xy[n1], xy[n2], xy[third(vs[1])])
        if s0 * s1 > 0:
            same += 1
    return nm, same


def main(prefix: Path) -> None:
    xy, tris1, _zones = read_gridbuilder(prefix)
    tris = tris1 - 1
    print(f"loaded nodes={len(xy)} tris={len(tris)}")
    nm0, ss0 = _verify(xy, tris)
    print(f"before: nonmanifold_edges={nm0} same_side_edges={ss0}")
    adj = _AdjMesh(xy, tris)
    n_kill = adj._sanitize_manifold()
    out_xy, out_tris = adj.export()
    locked = np.ones(len(out_xy), dtype=bool)
    out_xy, out_tris, _locked = _compact(out_xy, out_tris, locked)
    nm1, ss1 = _verify(out_xy, out_tris)
    print(f"sanitize killed={n_kill} -> nodes={len(out_xy)} tris={len(out_tris)}")
    print(f"after:  nonmanifold_edges={nm1} same_side_edges={ss1}")
    mesh = Mesh(
        xy=out_xy,
        fixed=_locked,
        source=np.zeros(len(out_xy), dtype=np.int8),
        triangles=out_tris,
    )
    write_gridbuilder(mesh, prefix, title=prefix.name)
    print(f"rewrote {prefix.name}.{{grd,xyc,in3,ean}}")
    # Leave .gpkg stale; remesh with plugin 0.8.46 to refresh it.


if __name__ == "__main__":
    p = Path(
        sys.argv[1]
        if len(sys.argv) > 1
        else r"C:\Work\Examples-Release\Demonstration\Grand River Watershed"
        r"\2_mesh\New_GWF_test_swf\New_GWF_test_swf"
    )
    main(p)
