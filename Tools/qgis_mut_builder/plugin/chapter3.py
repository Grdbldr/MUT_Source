"""Chapter 3 (Model Build) headings for the Define Model window.

``HEADINGS`` is the plugin's copy of the User's Guide outline. ``parse_chapter3``
reads the TeX so a test can fail when the guide gains, drops, or reorders a heading.
The installed plugin does not parse TeX; it uses ``HEADINGS``.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from pathlib import Path

# Display text for macros that appear in Chapter 3 headings.
_MACROS = {
    "gwf": "GWF",
    "swf": "SWF",
    "cln": "CLN",
    "mfus": "MODFLOW-USG",
}

_HEADING = re.compile(r"\\(subsubsection|subsection|section|input)\{")
_WRAPPER = re.compile(r"\\(?:textsf|textsc|textbf|emph|texttt)\{")

# One entry per heading, in guide order. ``status`` is controls, fixed_default, or not_in_plugin.
# ``page_id`` is the section page that shows this heading.
_STATUS: tuple[tuple[str, str], ...] = (
    ("project_setup", "controls"),
    ("template_mesh", "controls"),
    ("gwf", "fixed_default"),
    ("gwf_generate", "fixed_default"),
    ("gwf_top", "controls"),
    ("gwf_layers", "fixed_default"),
    ("gwf_connections", "not_in_plugin"),
    ("gwf_materials", "fixed_default"),
    ("gwf_zones", "not_in_plugin"),
    ("gwf_initial", "controls"),
    ("swf", "controls"),
    ("swf_generate", "controls"),
    ("swf_connections", "not_in_plugin"),
    ("swf_materials", "fixed_default"),
    ("swf_initial", "controls"),
    ("cln", "controls"),
    ("cln_generate", "controls"),
    ("cln_connections", "not_in_plugin"),
    ("cln_materials", "fixed_default"),
    ("cln_cross_section", "not_in_plugin"),
    ("cln_initial", "fixed_default"),
    ("boundary", "controls"),
    ("bc_head", "not_in_plugin"),
    ("bc_head_gwf", "not_in_plugin"),
    ("bc_head_swf", "not_in_plugin"),
    ("bc_head_cln", "not_in_plugin"),
    ("bc_drains", "controls"),
    ("bc_drains_gwf", "not_in_plugin"),
    ("bc_drains_swf", "controls"),
    ("bc_wells", "controls"),
    ("bc_wells_gwf", "not_in_plugin"),
    ("bc_wells_swf", "not_in_plugin"),
    ("bc_wells_cln", "controls"),
    ("bc_recharge", "controls"),
    ("bc_rch", "controls"),
    ("bc_evt", "fixed_default"),
    ("bc_rts", "fixed_default"),
    ("bc_gstr", "fixed_default"),
    ("bc_critical", "fixed_default"),
    ("bc_critical_swf", "fixed_default"),
    ("inactive", "not_in_plugin"),
    ("observations", "controls"),
    ("stress", "fixed_default"),
    ("output", "fixed_default"),
    ("solver", "fixed_default"),
    ("visualize", "fixed_default"),
    ("visualize_gwf", "not_in_plugin"),
    ("visualize_swf", "not_in_plugin"),
    ("visualize_cln", "not_in_plugin"),
)


@dataclass(frozen=True)
class Heading:
    """One Chapter 3 heading, top section or a heading nested under it."""

    id: str
    level: int  # 1 section, 2 subsection, 3 subsubsection
    title: str
    page_id: str
    status: str  # controls | fixed_default | not_in_plugin

    @property
    def is_section(self) -> bool:
        return self.level == 1


def guide_tex_path() -> Path:
    """User's Guide main file when this module is still inside the MUT_Source tree."""
    return Path(__file__).resolve().parents[3] / "Docs" / "User's Guide" / "MUT User's Guide.tex"


def expand_title(raw: str) -> str:
    """Turn a heading's TeX into the plain title shown in the plugin and the test."""
    text = raw.strip()
    # Unwrap font commands, innermost first, so \\textsf{RCH} becomes RCH.
    while True:
        match = _WRAPPER.search(text)
        if match is None:
            break
        inner, end = _braced(text, match.end() - 1)
        text = text[: match.start()] + inner + text[end:]
    for name, plain in _MACROS.items():
        text = re.sub(rf"\\{name}\b", plain, text)
    text = text.replace(r"\ ", " ").replace("~", " ").replace(r"\/", "")
    text = re.sub(r"\\[a-zA-Z]+\*?(?:\[[^\]]*\])?", "", text)
    text = text.replace("{", "").replace("}", "")
    return re.sub(r"\s+", " ", text).strip()


def parse_chapter3(main_tex: Path | None = None) -> list[tuple[int, str]]:
    """``(level, title)`` for every section, subsection and subsubsection in Chapter 3."""
    path = main_tex or guide_tex_path()
    text = _strip_comments(path.read_text(encoding="utf-8"))
    marker = r"\chapter{Model Build}"
    start = text.find(marker)
    if start < 0:
        raise ValueError(f"{path} has no {marker}")
    rest = text[start + len(marker) :]
    nxt = re.search(r"\\chapter\{", rest)
    body = rest if nxt is None else rest[: nxt.start()]
    return _walk(body, path.parent)


def _walk(body: str, folder: Path) -> list[tuple[int, str]]:
    found: list[tuple[int, str]] = []
    levels = {"section": 1, "subsection": 2, "subsubsection": 3}
    pos = 0
    while True:
        match = _HEADING.search(body, pos)
        if match is None:
            break
        kind = match.group(1)
        title, pos = _braced(body, match.end() - 1)
        if kind == "input":
            included = folder / f"{title.strip()}.tex"
            if included.is_file():
                found.extend(_walk(_strip_comments(included.read_text(encoding="utf-8")), folder))
            continue
        found.append((levels[kind], expand_title(title)))
    return found


def _braced(text: str, open_at: int) -> tuple[str, int]:
    """Return the inside of the brace group that starts at ``open_at``, and the index after it."""
    if text[open_at] != "{":
        raise ValueError("expected '{'")
    depth = 0
    for index in range(open_at, len(text)):
        char = text[index]
        escaped = index > 0 and text[index - 1] == "\\"
        if char == "{" and not escaped:
            depth += 1
        elif char == "}" and not escaped:
            depth -= 1
            if depth == 0:
                return text[open_at + 1 : index], index + 1
    raise ValueError("unbalanced braces")


def _strip_comments(text: str) -> str:
    lines = []
    for line in text.splitlines():
        kept = []
        index = 0
        while index < len(line):
            if line[index] == "%" and (index == 0 or line[index - 1] != "\\"):
                break
            kept.append(line[index])
            index += 1
        lines.append("".join(kept))
    return "\n".join(lines)


def _build_headings(titles: list[tuple[int, str]]) -> tuple[Heading, ...]:
    if len(titles) != len(_STATUS):
        # Still build what we can so a failing test can print both sides.
        pass
    page_id = ""
    built: list[Heading] = []
    for index, (level, title) in enumerate(titles):
        heading_id, status = _STATUS[index] if index < len(_STATUS) else (f"heading_{index}", "not_in_plugin")
        if level == 1:
            page_id = heading_id
        built.append(Heading(heading_id, level, title, page_id, status))
    return tuple(built)


def load_headings(main_tex: Path | None = None) -> tuple[Heading, ...]:
    """Headings from the guide, with the statuses stored in this module. Used by the test."""
    return _build_headings(parse_chapter3(main_tex))


# Filled at import from the guide when the TeX is beside the source tree, otherwise from the
# last-known titles below so an installed copy (no User's Guide) still builds the window.
_FALLBACK_TITLES: tuple[tuple[int, str], ...] = (
    (1, "Project Setup"),
    (1, "Defining the Template Mesh"),
    (1, "Groundwater Flow (GWF) Domain"),
    (2, "Generating a Layered GWF Domain"),
    (3, "Defining the Top Elevation"),
    (3, "Adding Layers"),
    (3, "Cell Connection Properties"),
    (3, "Material Properties"),
    (3, "Material Zones"),
    (3, "Initial Conditions"),
    (1, "Surface Water Flow (SWF) Domain"),
    (2, "Generating a SWF Domain"),
    (3, "Cell Connection Properties"),
    (3, "Material Properties"),
    (3, "Initial Conditions"),
    (1, "Connected Linear Network (CLN) Domain"),
    (2, "Generating a CLN Domain"),
    (3, "Cell Connection Properties"),
    (3, "Material Properties"),
    (3, "General Cross-Section Geometry (Tabular)"),
    (3, "Initial Conditions"),
    (1, "Boundary Conditions"),
    (2, "Specified Head (Constant Head)"),
    (3, "GWF Domain"),
    (3, "SWF Domain"),
    (3, "CLN Domain"),
    (2, "Drains"),
    (3, "GWF Domain"),
    (3, "SWF Domain (drain return)"),
    (2, "Specified Flux (Wells)"),
    (3, "GWF Domain"),
    (3, "SWF Domain"),
    (3, "CLN Domain"),
    (2, "Recharge"),
    (3, "Constant-rate recharge (RCH)"),
    (2, "Evapotranspiration (EVT)"),
    (3, "Transient recharge (RTS)"),
    (3, "General Spatio-Temporal Recharge (GSTR)"),
    (2, "Critical Depth Outflow"),
    (3, "SWF Domain"),
    (1, "Inactive MODFLOW-USG Cells"),
    (1, "Observation Points"),
    (1, "Stress Periods"),
    (1, "Output Control"),
    (1, "Solver Parameters"),
    (1, "3D Model Build Visualization"),
    (2, "GWF Domain"),
    (2, "SWF Domain"),
    (2, "CLN Domain"),
)


# Static copy of the guide outline. A Chapter 3 edit fails test_chapter3_sections
# until this tuple and ``_STATUS`` are updated. Panels are attached by ``id``.
HEADINGS: tuple[Heading, ...] = _build_headings(list(_FALLBACK_TITLES))


def sections() -> tuple[Heading, ...]:
    return tuple(h for h in HEADINGS if h.is_section)


def children(page_id: str) -> tuple[Heading, ...]:
    """Subsection and subsubsection headings that belong on ``page_id``."""
    return tuple(h for h in HEADINGS if h.page_id == page_id and not h.is_section)
