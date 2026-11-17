"""Rectangle coordinates and the MUT instructions that rebuild them.

The graded walk matches GenerateRectanglesInteractive: the first step is the
start size, later steps grow by the stretch factor up to the max size, and a
station is kept only while it has not reached or passed the end.
"""

from __future__ import annotations

from datetime import datetime
from pathlib import Path

from .project import SEPARATION, CartesianProject, GradeRow, GridError, LENGTH_UNITS

_BAD_NAME = '<>:"/\\|?*'


def format_number(value: float) -> str:
    text = format(float(value), ".12g")
    if text in ("-0", "-0.0"):
        return "0"
    return text


def uniform_nodes(length: float, count: int, origin: float) -> list[float]:
    """Nodes from ``origin`` through ``origin + length``, ``count`` rectangles."""
    if count < 1:
        raise GridError("Rectangle count must be at least 1.")
    if length <= 0:
        raise GridError("Length must be positive.")
    step = length / count
    return [origin + index * step for index in range(count + 1)]


def parse_coordinate_list(text: str, axis: str) -> list[float]:
    """Strictly increasing coordinates. Commas and whitespace both separate values."""
    parts = text.replace(",", " ").split()
    if not parts:
        raise GridError(f"Enter {axis} coordinates.")
    try:
        values = [float(part) for part in parts]
    except ValueError as exc:
        raise GridError(f"{axis} coordinates must be numbers.") from exc
    if len(values) < 2:
        raise GridError(f"{axis} needs at least two coordinates.")
    for left, right in zip(values, values[1:]):
        if not right > left:
            raise GridError(
                f"{axis} coordinates must be strictly increasing. "
                f"{format_number(right)} does not follow {format_number(left)}."
            )
    return values


def grade_stations(start: float, end: float, step: float, factor: float, cap: float) -> list[float]:
    """Stations from one grade row, including both ends. Not sorted."""
    if step == 0:
        raise GridError("Start size must not be zero.")
    if factor <= 0:
        raise GridError("Stretch factor must be positive.")
    if cap <= 0:
        raise GridError("Max size must be positive.")
    stations = [start, end]
    if start == end:
        return stations
    reverse = start > end
    dx = -abs(step) if reverse else abs(step)
    limit = -abs(cap) if reverse else abs(cap)
    current = start
    for _ in range(10_000_000):
        current = current + dx
        if reverse:
            if not current > end:
                break
        elif not current < end:
            break
        stations.append(current)
        dx = max(dx * factor, limit) if reverse else min(dx * factor, limit)
        if dx == 0.0:
            raise GridError("Grade step became zero.")
    else:
        raise GridError("Grade did not reach the end station.")
    return stations


def merge_stations(values: list[float], separation: float = SEPARATION) -> list[float]:
    """Sort and drop a value closer than ``separation`` to the one already kept."""
    if not values:
        return []
    ordered = sorted(values)
    kept = [ordered[0]]
    for value in ordered[1:]:
        if value - kept[-1] < separation:
            continue
        kept.append(value)
    return kept


def graded_axis(limit_a: float, limit_b: float, grades: list[GradeRow]) -> list[float]:
    raw = [limit_a, limit_b]
    for row in grades:
        raw.extend(grade_stations(*row.as_tuple()))
    merged = merge_stations(raw)
    if len(merged) < 2:
        raise GridError("Need at least two coordinates more than 0.0001 apart.")
    return merged


def coordinates(project: CartesianProject) -> tuple[list[float], list[float]]:
    """Node coordinates of the grid selected on ``project``."""
    if project.grid == "uniform":
        return (
            uniform_nodes(project.x_length, project.x_count, project.x_origin),
            uniform_nodes(project.y_length, project.y_count, project.y_origin),
        )
    if project.grid == "variable":
        return (
            parse_coordinate_list(project.x_coordinates, "X"),
            parse_coordinate_list(project.y_coordinates, "Y"),
        )
    if project.grid == "graded":
        return (
            graded_axis(project.xmin, project.xmax, project.x_grades),
            graded_axis(project.ymin, project.ymax, project.y_grades),
        )
    raise GridError(f"Unknown grid '{project.grid}'.")


def quad_rings(xs: list[float], ys: list[float]) -> list[list[tuple[float, float]]]:
    """Closed quad rings, southwest-southeast-northeast-northwest, one per rectangle."""
    rings: list[list[tuple[float, float]]] = []
    for row in range(len(ys) - 1):
        for column in range(len(xs) - 1):
            x0, x1 = xs[column], xs[column + 1]
            y0, y1 = ys[row], ys[row + 1]
            rings.append([(x0, y0), (x1, y0), (x1, y1), (x0, y1), (x0, y0)])
    return rings


def _grade_lines(keyword: str, rows: list[GradeRow]) -> list[str]:
    lines: list[str] = []
    for row in rows:
        lines.append(f"    {keyword}")
        values = ", ".join(format_number(value) for value in row.as_tuple())
        lines.append(f"    {values}")
    return lines


def rectangle_instruction(project: CartesianProject) -> str:
    """The template instruction, including its data lines. Ends with a newline."""
    coordinates(project)
    if project.grid == "uniform":
        return (
            "    generate uniform rectangles\n"
            f"    {format_number(project.x_length)}, {int(project.x_count)}, "
            f"{format_number(project.x_origin)}\n"
            f"    {format_number(project.y_length)}, {int(project.y_count)}, "
            f"{format_number(project.y_origin)}\n"
        )
    if project.grid == "variable":
        xs = parse_coordinate_list(project.x_coordinates, "X")
        ys = parse_coordinate_list(project.y_coordinates, "Y")
        return (
            "    generate variable rectangles\n"
            f"    {len(xs)}\n"
            f"    {', '.join(format_number(value) for value in xs)}\n"
            f"    {len(ys)}\n"
            f"    {', '.join(format_number(value) for value in ys)}\n"
        )
    if project.grid == "graded":
        lines = [
            "    generate rectangles interactive",
            "    extents",
            f"    {format_number(project.xmin)}, {format_number(project.xmax)}",
            f"    {format_number(project.ymin)}, {format_number(project.ymax)}",
        ]
        lines.extend(_grade_lines("xgrade", project.x_grades))
        lines.extend(_grade_lines("ygrade", project.y_grades))
        lines.append("    end generate rectangles interactive")
        return "\n".join(lines) + "\n"
    raise GridError(f"Unknown grid '{project.grid}'.")


def build_mut(project: CartesianProject) -> str:
    if project.length_units not in LENGTH_UNITS:
        raise GridError("Length units must be meters, feet, or centimeters.")
    stamp = datetime.now().isoformat(timespec="seconds")
    return (
        f"! {project.name} - Cartesian template written by MUT Cartesian Model\n"
        f"! Generated {stamp}\n"
        "! This build stops at the template mesh. It does not generate a GWF domain.\n"
        "\n"
        "units of length\n"
        f"{project.length_units}\n"
        "\n"
        "build modflow usg\n"
        f"{rectangle_instruction(project)}"
        "end build modflow usg\n"
    )


def post_mut(project: CartesianProject) -> str:
    stamp = datetime.now().isoformat(timespec="seconds")
    return (
        f"! {project.name} - auto-generated by MUT Cartesian Model\n"
        "! Run after usgs_1: mut _post\n"
        f"! Generated {stamp}\n"
        "postprocess existing modflow model\n"
        "    modflow\n"
    )


def model_directory(project: CartesianProject) -> Path:
    clean = project.name.strip()
    if not clean or any(char in clean for char in _BAD_NAME):
        raise GridError('Model name cannot be empty or contain \\ / : * ? " < > |')
    if not project.output_folder.strip():
        raise GridError("Choose an output folder.")
    return Path(project.output_folder) / "3_models" / clean


def write_model(project: CartesianProject, yaml_path: Path | None = None) -> Path:
    """Write ``_build.mut``, ``_post.mut``, and ``cartesian.yaml``. Return the model folder."""
    folder = model_directory(project)
    text = build_mut(project)
    folder.mkdir(parents=True, exist_ok=True)
    (folder / "_build.mut").write_text(text, encoding="utf-8")
    (folder / "_post.mut").write_text(post_mut(project), encoding="utf-8")
    project.save(Path(yaml_path) if yaml_path is not None else project.yaml_path())
    return folder
