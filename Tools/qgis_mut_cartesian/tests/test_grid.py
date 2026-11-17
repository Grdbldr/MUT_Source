"""Coordinate rules shared with GenerateRectanglesInteractive.

    py -3 tests/test_grid.py
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from core.grid import (  # noqa: E402
    build_mut,
    grade_stations,
    graded_axis,
    merge_stations,
    model_directory,
    parse_coordinate_list,
    quad_rings,
    rectangle_instruction,
    uniform_nodes,
    write_model,
)
from core.project import CartesianProject, GradeRow, GridError  # noqa: E402


class UniformTests(unittest.TestCase):
    def test_negative_origin(self) -> None:
        nodes = uniform_nodes(101.0, 101, -0.5)
        self.assertEqual(len(nodes), 102)
        self.assertEqual(nodes[0], -0.5)
        self.assertEqual(nodes[-1], 100.5)
        self.assertEqual(nodes[1], 0.5)
        self.assertTrue(all(right > left for left, right in zip(nodes, nodes[1:])))

    def test_rejects_non_positive_length_and_count(self) -> None:
        with self.assertRaises(GridError):
            uniform_nodes(0.0, 4, -10.0)
        with self.assertRaises(GridError):
            uniform_nodes(-5.0, 4, 0.0)
        with self.assertRaises(GridError):
            uniform_nodes(10.0, 0, 0.0)


class VariableTests(unittest.TestCase):
    def test_commas_and_whitespace(self) -> None:
        self.assertEqual(parse_coordinate_list("-50, 0\n50", "X"), [-50.0, 0.0, 50.0])

    def test_decreasing_list_is_rejected(self) -> None:
        with self.assertRaises(GridError):
            parse_coordinate_list("1, 0", "X")

    def test_equal_neighbours_are_rejected(self) -> None:
        with self.assertRaises(GridError):
            parse_coordinate_list("0 0 1", "Y")


class GradeTests(unittest.TestCase):
    def test_forward_stretch_and_cap(self) -> None:
        # First step is 1, then 2, 4, 8 (capped). 16 would pass the end.
        self.assertEqual(
            merge_stations(grade_stations(0, 16, 1, 2, 8)),
            [0, 1, 3, 7, 15, 16],
        )

    def test_first_step_is_not_capped(self) -> None:
        self.assertEqual(
            merge_stations(grade_stations(0, 20, 10, 1, 4)),
            [0, 10, 14, 18, 20],
        )

    def test_step_past_the_end_keeps_the_endpoints(self) -> None:
        self.assertEqual(merge_stations(grade_stations(0, 1, 5, 1, 5)), [0, 1])

    def test_reverse_grade(self) -> None:
        self.assertEqual(
            merge_stations(grade_stations(16, 0, 1, 2, 8)),
            [0, 1, 9, 13, 15, 16],
        )

    def test_merge_within_separation(self) -> None:
        self.assertEqual(merge_stations([0.0, 5e-5, 1.0]), [0.0, 1.0])
        self.assertEqual(merge_stations([0.0, 0.0001]), [0.0, 0.0001])

    def test_graded_axis_unions_extents_and_rows(self) -> None:
        row = GradeRow(start=-10, end=10, step=10, factor=1, cap=10)
        self.assertEqual(graded_axis(-50, 50, [row]), [-50, -10, 0, 10, 50])


class InstructionTests(unittest.TestCase):
    def test_uniform_instruction_writes_the_offset(self) -> None:
        project = CartesianProject(
            name="Strip",
            output_folder=".",
            grid="uniform",
            x_length=101.0,
            x_count=101,
            x_origin=-0.5,
            y_length=1.0,
            y_count=1,
            y_origin=-0.5,
        )
        text = build_mut(project)
        self.assertIn("units of length\nmeters\n", text)
        self.assertIn("generate uniform rectangles\n", text)
        self.assertIn("101, 101, -0.5\n", text)
        self.assertIn("1, 1, -0.5\n", text)
        self.assertIn("end build modflow usg\n", text)
        self.assertIn("does not generate a GWF domain", text)

    def test_variable_instruction_uses_the_list_length(self) -> None:
        project = CartesianProject(
            name="Var",
            output_folder=".",
            grid="variable",
            x_coordinates="-2, 0, 3",
            y_coordinates="-1, 4",
        )
        text = rectangle_instruction(project)
        self.assertIn("generate variable rectangles\n", text)
        self.assertIn("    3\n    -2, 0, 3\n    2\n    -1, 4\n", text)

    def test_graded_instruction_block(self) -> None:
        project = CartesianProject(
            name="Graded",
            output_folder=".",
            grid="graded",
            xmin=-50,
            xmax=50,
            ymin=-40,
            ymax=40,
            x_grades=[GradeRow(0, 16, 1, 2, 8)],
            y_grades=[],
        )
        text = rectangle_instruction(project)
        self.assertIn("generate rectangles interactive\n", text)
        self.assertIn("    extents\n    -50, 50\n    -40, 40\n", text)
        self.assertIn("    xgrade\n    0, 16, 1, 2, 8\n", text)
        self.assertNotIn("ygrade", text)
        self.assertTrue(text.strip().endswith("end generate rectangles interactive"))

    def test_quad_ring_order(self) -> None:
        self.assertEqual(
            quad_rings([-1.0, 1.0], [-2.0, 2.0]),
            [[(-1.0, -2.0), (1.0, -2.0), (1.0, 2.0), (-1.0, 2.0), (-1.0, -2.0)]],
        )

    def test_write_model_and_reload(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            project = CartesianProject(
                name="Origin",
                output_folder=str(folder),
                grid="uniform",
                x_origin=-50,
                y_origin=-50,
            )
            model = write_model(project)
            self.assertEqual(model, folder / "3_models" / "Origin")
            self.assertTrue((model / "_build.mut").is_file())
            self.assertTrue((model / "_post.mut").is_file())
            self.assertIn("postprocess existing modflow model\n    modflow\n", (model / "_post.mut").read_text(encoding="utf-8"))
            loaded = CartesianProject.load(folder / "cartesian.yaml")
            self.assertEqual(loaded.name, "Origin")
            self.assertEqual(loaded.x_origin, -50)
            self.assertEqual(loaded.grid, "uniform")

    def test_model_name_rejects_path_characters(self) -> None:
        project = CartesianProject(name="a/b", output_folder=".")
        with self.assertRaises(GridError):
            model_directory(project)


if __name__ == "__main__":
    unittest.main()
