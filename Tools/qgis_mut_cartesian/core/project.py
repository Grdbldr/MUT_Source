"""Settings for a local Cartesian MUT template. Stored in cartesian.yaml."""

from __future__ import annotations

from dataclasses import dataclass, field
from pathlib import Path

import yaml

LENGTH_UNITS = ("meters", "feet", "centimeters")
# NumericalMesh MinSeparationDistance. Stations closer than this are one station.
SEPARATION = 0.0001


class GridError(ValueError):
    """The rectangle inputs cannot be written or drawn."""


@dataclass
class GradeRow:
    """One xgrade or ygrade record: from, to, start size, stretch, max size."""

    start: float = -50.0
    end: float = 50.0
    step: float = 5.0
    factor: float = 1.5
    cap: float = 20.0

    def as_tuple(self) -> tuple[float, float, float, float, float]:
        return (self.start, self.end, self.step, self.factor, self.cap)

    def to_dict(self) -> dict[str, float]:
        return {
            "start": self.start,
            "end": self.end,
            "step": self.step,
            "factor": self.factor,
            "cap": self.cap,
        }

    @classmethod
    def from_dict(cls, data: dict) -> GradeRow:
        return cls(
            start=float(data["start"]),
            end=float(data["end"]),
            step=float(data["step"]),
            factor=float(data["factor"]),
            cap=float(data["cap"]),
        )


@dataclass
class CartesianProject:
    name: str = ""
    output_folder: str = ""
    length_units: str = "meters"
    grid: str = "uniform"
    x_length: float = 100.0
    x_count: int = 10
    x_origin: float = -50.0
    y_length: float = 100.0
    y_count: int = 10
    y_origin: float = -50.0
    x_coordinates: str = "-50, 0, 50"
    y_coordinates: str = "-50, 0, 50"
    xmin: float = -50.0
    xmax: float = 50.0
    ymin: float = -50.0
    ymax: float = 50.0
    x_grades: list[GradeRow] = field(default_factory=lambda: [GradeRow()])
    y_grades: list[GradeRow] = field(default_factory=lambda: [GradeRow()])

    def yaml_path(self) -> Path:
        return Path(self.output_folder) / "cartesian.yaml"

    def to_dict(self) -> dict:
        return {
            "name": self.name,
            "output_folder": self.output_folder,
            "length_units": self.length_units,
            "grid": self.grid,
            "x_length": self.x_length,
            "x_count": self.x_count,
            "x_origin": self.x_origin,
            "y_length": self.y_length,
            "y_count": self.y_count,
            "y_origin": self.y_origin,
            "x_coordinates": self.x_coordinates,
            "y_coordinates": self.y_coordinates,
            "xmin": self.xmin,
            "xmax": self.xmax,
            "ymin": self.ymin,
            "ymax": self.ymax,
            "x_grades": [row.to_dict() for row in self.x_grades],
            "y_grades": [row.to_dict() for row in self.y_grades],
        }

    @classmethod
    def from_dict(cls, data: dict) -> CartesianProject:
        def grades(key: str) -> list[GradeRow]:
            if key not in data:
                return [GradeRow()]
            return [GradeRow.from_dict(item) for item in data[key]]

        return cls(
            name=str(data.get("name", "")),
            output_folder=str(data.get("output_folder", "")),
            length_units=str(data.get("length_units", "meters")),
            grid=str(data.get("grid", "uniform")),
            x_length=float(data.get("x_length", 100.0)),
            x_count=int(data.get("x_count", 10)),
            x_origin=float(data.get("x_origin", -50.0)),
            y_length=float(data.get("y_length", 100.0)),
            y_count=int(data.get("y_count", 10)),
            y_origin=float(data.get("y_origin", -50.0)),
            x_coordinates=str(data.get("x_coordinates", "-50, 0, 50")),
            y_coordinates=str(data.get("y_coordinates", "-50, 0, 50")),
            xmin=float(data.get("xmin", -50.0)),
            xmax=float(data.get("xmax", 50.0)),
            ymin=float(data.get("ymin", -50.0)),
            ymax=float(data.get("ymax", 50.0)),
            x_grades=grades("x_grades"),
            y_grades=grades("y_grades"),
        )

    def save(self, path: Path | None = None) -> Path:
        dest = Path(path) if path is not None else self.yaml_path()
        dest.parent.mkdir(parents=True, exist_ok=True)
        with dest.open("w", encoding="utf-8") as handle:
            yaml.safe_dump(self.to_dict(), handle, sort_keys=False, allow_unicode=True)
        return dest

    @classmethod
    def load(cls, path: Path) -> CartesianProject:
        with Path(path).open(encoding="utf-8") as handle:
            data = yaml.safe_load(handle) or {}
        if not isinstance(data, dict):
            raise GridError(f"{path} is not a Cartesian project file.")
        return cls.from_dict(data)
