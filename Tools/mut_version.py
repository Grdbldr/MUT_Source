#!/usr/bin/env python3
"""Cut the next MUT version, build Release|x64 if needed, and run verification.

The version number is yyyy.nnn, read from MUTVersion in GeneralRoutines.f90.
If today's calendar year is ahead of yyyy, the next version is that year and
000. If the years match, the three-digit counter is incremented. If the clock
year is behind the version year, the command stops and does not write.

    python Tools/mut_version.py --dry-run
    python Tools/mut_version.py
    python Tools/mut_version.py --self-test

Does not commit, push, or copy Examples-Release onto Examples-Base.
"""

from __future__ import annotations

import argparse
import os
import re
import subprocess
import sys
from datetime import date
from pathlib import Path

_HERE = Path(__file__).resolve().parent
_REPO = _HERE.parent
_GENERAL = _REPO / "GeneralRoutines.f90"
_GUIDE = _REPO / "Docs" / "User's Guide" / "MUT User's Guide.tex"
_MODIFICATIONS = _REPO / "Docs" / "User's Guide" / "Modifications.tex"
_PROGRESS = _REPO / "Docs" / "ai" / "PROGRESS.md"
_RELEASE_EXE = _REPO / "x64" / "Release" / "Modflow-User-Tools.exe"
_SOLUTION = _REPO / "Modflow-User-Tools.sln"
_VERIFY = _HERE / "verify_release.ps1"

_MONTHS = (
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
)

_VERSION = re.compile(r"^(\d{4})\.(\d{3})$")
_MUTVERSION = re.compile(
    r"(MUTVersion\s*=\s*')(\d{4}\.\d{3})(\s+)(DEBUG|RELEASE)(')"
)
_TITLE_VERSION = re.compile(r"(Version\s+)\d{4}\.\d{3}")
_TITLE_DATE = re.compile(
    r"^(\s*)(" + "|".join(_MONTHS) + r")(\s+)(\d{4})(\\\\)$",
    re.MULTILINE,
)

DEFAULT_NOTE = (
    r"New developer command \fpath{Tools\mut_version.py} "
    r"(Appendix~\ref{sec:mut_version}). "
    r"On the first version of a calendar year it sets the version to that year "
    r"and 000 (for example 2026.000). Later versions in the same year increment "
    r"the three-digit counter. The command writes the version into the source "
    r"and this User's Guide, builds \texttt{Release|x64} when "
    r"\fpath{x64\Release\Modflow-User-Tools.exe} does not already contain that "
    r"version, and runs the verification suite."
)


class ClockBehind(ValueError):
    """The calendar year is earlier than the year already in MUTVersion."""


def next_version(current: str, today: date) -> str:
    """Return the next yyyy.nnn for a version cut on today."""
    match = _VERSION.fullmatch(current.strip())
    if not match:
        raise ValueError(f"Unexpected MUTVersion format: {current!r}")
    year = int(match.group(1))
    number = int(match.group(2))
    if today.year > year:
        return f"{today.year}.000"
    if today.year < year:
        raise ClockBehind(
            f"Clock year {today.year} is behind MUTVersion year {year} ({current})"
        )
    if number >= 999:
        raise ValueError(f"Version counter for {year} is already 999")
    return f"{year}.{number + 1:03d}"


def _read_text(path: Path) -> tuple[str, str, str, bool]:
    raw = path.read_bytes()
    bom = raw.startswith(b"\xef\xbb\xbf")
    body = raw[3:] if bom else raw
    newline = "\r\n" if b"\r\n" in body else "\n"
    encoding = "utf-8"
    try:
        text = body.decode("utf-8")
    except UnicodeDecodeError:
        encoding = "cp1252"
        text = body.decode("cp1252")
    text = text.replace("\r\n", "\n").replace("\r", "\n")
    return text, newline, encoding, bom


def _write_text(path: Path, text: str, newline: str, encoding: str, bom: bool) -> None:
    data = text.replace("\n", newline).encode(encoding)
    if bom:
        data = b"\xef\xbb\xbf" + data
    path.write_bytes(data)


def version_in_source(text: str) -> str:
    found = [match.group(2) for match in _MUTVERSION.finditer(text)]
    if len(found) != 2:
        raise ValueError(
            f"Expected two MUTVersion assignments in GeneralRoutines.f90, found {len(found)}"
        )
    if found[0] != found[1]:
        raise ValueError(f"DEBUG and RELEASE MUTVersion differ: {found[0]} vs {found[1]}")
    return found[0]


def update_general_routines(text: str, version: str) -> str:
    count = 0

    def repl(match: re.Match[str]) -> str:
        nonlocal count
        count += 1
        return f"{match.group(1)}{version}{match.group(3)}{match.group(4)}{match.group(5)}"

    updated = _MUTVERSION.sub(repl, text)
    if count != 2:
        raise ValueError(
            f"Expected to update two MUTVersion assignments, updated {count}"
        )
    return updated


def update_title_page(text: str, version: str, today: date) -> str:
    updated, nver = _TITLE_VERSION.subn(rf"\g<1>{version}", text, count=1)
    if nver != 1:
        raise ValueError("User's Guide title page has no Version yyyy.nnn line")
    month = _MONTHS[today.month - 1]

    def repl_date(match: re.Match[str]) -> str:
        return f"{match.group(1)}{month}{match.group(3)}{today.year}{match.group(5)}"

    updated, ndate = _TITLE_DATE.subn(repl_date, updated, count=1)
    if ndate != 1:
        raise ValueError("User's Guide title page has no month-year line")
    return updated


def update_modifications(text: str, version: str, note: str) -> str:
    label = f"\\label{{changes:{version}}}"
    if label in text:
        return text
    marker = "\\label{chapter:modifications}\n"
    if marker not in text:
        raise ValueError("Modifications.tex is missing \\label{chapter:modifications}")
    block = (
        f"{label}\n"
        f"Changes in version {version}:\n"
        "\\begin{itemize}\n"
        f"\\item {note}\n"
        "\\end{itemize}\n\n"
    )
    return text.replace(marker, marker + block, 1)


def update_progress(text: str, version: str, today: date) -> str:
    replacements = (
        (
            re.compile(r"^\*\*Last updated:\*\*.*$", re.MULTILINE),
            f"**Last updated:** {today.isoformat()}",
        ),
        (
            re.compile(r"^\*\*Version in code:\*\*.*$", re.MULTILINE),
            f"**Version in code:** {version} (`GeneralRoutines.f90`)",
        ),
        (
            re.compile(r"^\*\*Version in User's Guide:\*\*.*$", re.MULTILINE),
            f"**Version in User's Guide:** {version} (title page and Modifications.tex)",
        ),
    )
    for pattern, repl in replacements:
        text, count = pattern.subn(repl, text, count=1)
        if count != 1:
            raise ValueError(f"PROGRESS.md is missing a header line matching {pattern.pattern}")
    return text


def _rewrite(path: Path, updater) -> None:
    text, newline, encoding, bom = _read_text(path)
    _write_text(path, updater(text), newline, encoding, bom)


def release_exe_has_version(version: str) -> bool:
    if not _RELEASE_EXE.is_file():
        return False
    data = _RELEASE_EXE.read_bytes()
    needle = version.encode("ascii")
    return needle in data or needle.decode("ascii").encode("utf-16le") in data


def find_devenv() -> Path:
    program_files_x86 = os.environ.get("ProgramFiles(x86)", r"C:\Program Files (x86)")
    vswhere = Path(program_files_x86) / "Microsoft Visual Studio" / "Installer" / "vswhere.exe"
    if not vswhere.is_file():
        raise FileNotFoundError(f"vswhere.exe not found: {vswhere}")
    proc = subprocess.run(
        [str(vswhere), "-latest", "-property", "installationPath"],
        capture_output=True,
        text=True,
        check=False,
    )
    install = (proc.stdout or "").strip().splitlines()
    if proc.returncode != 0 or not install or not install[0].strip():
        raise RuntimeError(
            "vswhere -latest did not return a Visual Studio installation path"
        )
    devenv = Path(install[0].strip()) / "Common7" / "IDE" / "devenv.com"
    if not devenv.is_file():
        raise FileNotFoundError(f"devenv.com not found: {devenv}")
    return devenv


def build_release() -> None:
    devenv = find_devenv()
    print(f"Building Release|x64 with {devenv}")
    proc = subprocess.run(
        [str(devenv), str(_SOLUTION), "/Build", "Release|x64"],
        cwd=str(_REPO),
        check=False,
    )
    if proc.returncode != 0:
        raise SystemExit(f"Release|x64 build failed (exit {proc.returncode})")


def run_verification() -> None:
    if not _VERIFY.is_file():
        raise SystemExit(f"verify_release.ps1 not found: {_VERIFY}")
    print(f"Running {_VERIFY}")
    proc = subprocess.run(
        [
            "powershell",
            "-NoProfile",
            "-ExecutionPolicy",
            "Bypass",
            "-File",
            str(_VERIFY),
        ],
        cwd=str(_REPO),
        check=False,
    )
    if proc.returncode != 0:
        raise SystemExit(f"verify_release.ps1 failed (exit {proc.returncode})")


def apply_version(version: str, today: date, note: str) -> None:
    _rewrite(_GENERAL, lambda text: update_general_routines(text, version))
    _rewrite(_GUIDE, lambda text: update_title_page(text, version, today))
    _rewrite(_MODIFICATIONS, lambda text: update_modifications(text, version, note))
    _rewrite(_PROGRESS, lambda text: update_progress(text, version, today))
    print(f"Wrote version {version} into source and manuals")


def self_test() -> None:
    assert next_version("2025.039", date(2026, 11, 1)) == "2026.000"
    assert next_version("2026.000", date(2026, 11, 2)) == "2026.001"
    assert next_version("2025.039", date(2025, 12, 31)) == "2025.040"
    assert next_version("2025.009", date(2025, 1, 1)) == "2025.010"
    try:
        next_version("2026.000", date(2025, 1, 1))
    except ClockBehind:
        pass
    else:
        raise AssertionError("expected ClockBehind when the clock year is behind")
    sample = (
        "        character(37) :: MUTVersion='2025.039  DEBUG'\n"
        "        character(37) :: MUTVersion='2025.039 RELEASE'\n"
    )
    assert version_in_source(sample) == "2025.039"
    updated = update_general_routines(sample, "2026.000")
    assert "MUTVersion='2026.000  DEBUG'" in updated
    assert "MUTVersion='2026.000 RELEASE'" in updated
    print("mut_version self-test passed")


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=(
            "Cut the next MUT version, update the User's Guide, "
            "build Release|x64 if the executable is stale, and run verification."
        )
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Print the next version and do not write, build, or verify",
    )
    parser.add_argument(
        "--self-test",
        action="store_true",
        help="Check the version rule and exit",
    )
    parser.add_argument(
        "--skip-write",
        action="store_true",
        help="Keep the version already in GeneralRoutines.f90 (resume a build or verify)",
    )
    parser.add_argument(
        "--skip-build",
        action="store_true",
        help="Do not build Release|x64",
    )
    parser.add_argument(
        "--skip-verify",
        action="store_true",
        help="Do not run verify_release.ps1",
    )
    parser.add_argument(
        "--note",
        default=DEFAULT_NOTE,
        help="LaTeX item text for the new Modifications.tex section",
    )
    parser.add_argument(
        "--date",
        default="",
        help="Override today's date as YYYY-MM-DD (tests and dry runs)",
    )
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    if args.self_test:
        self_test()
        return 0
    if args.date:
        today = date.fromisoformat(args.date)
    else:
        today = date.today()

    source_text, _, _, _ = _read_text(_GENERAL)
    current = version_in_source(source_text)
    if args.skip_write:
        version = current
        print(f"Keeping MUTVersion {version}")
    else:
        try:
            version = next_version(current, today)
        except ClockBehind as exc:
            print(exc, file=sys.stderr)
            return 2
        print(f"Current MUTVersion {current} -> {version} ({today.isoformat()})")

    if args.dry_run:
        return 0

    if not args.skip_write:
        apply_version(version, today, args.note)

    if args.skip_build:
        print("Skipping Release|x64 build")
    elif release_exe_has_version(version):
        print(f"{_RELEASE_EXE} already contains {version}; skipping build")
    else:
        build_release()
        if not release_exe_has_version(version):
            raise SystemExit(
                f"Release build finished but {_RELEASE_EXE} does not contain {version}"
            )

    if args.skip_verify:
        print("Skipping verify_release.ps1")
    else:
        run_verification()
    print(f"Version {version} is current")
    return 0


if __name__ == "__main__":
    sys.exit(main())
