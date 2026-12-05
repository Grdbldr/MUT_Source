"""Emit Docs/User's Guide/ReleaseComparison.tex and copy PNGs into Imagery/verification."""

from __future__ import annotations

import shutil
from pathlib import Path

from parse_batch import frame_folder_hint, match_folder, slug

_SPECIAL = {
    "\\": r"\textbackslash{}",
    "&": r"\&",
    "%": r"\%",
    "$": r"\$",
    "#": r"\#",
    "_": r"\_",
    "{": r"\{",
    "}": r"\}",
    "~": r"\textasciitilde{}",
    "^": r"\textasciicircum{}",
}


def tex_escape(text: str) -> str:
    return "".join(_SPECIAL.get(ch, ch) for ch in text)


def tex_fpath(path: str) -> str:
    """Wrap a filesystem path in the guide's breakable \\fpath macro."""
    return r"\fpath{" + path.replace("%", r"\%").replace("#", r"\#") + "}"


def _export_note_tex(note: str) -> str:
    head, sep, path = note.partition(" via ")
    if not sep:
        return tex_escape(note)
    return tex_escape(head + sep) + tex_fpath(path)


def write_stub(tex_path: Path) -> None:
    """Committed placeholder so pdflatex works before a verification run."""
    tex_path.parent.mkdir(parents=True, exist_ok=True)
    tex_path.write_text(
        r"""\section{Comparison results}
This section compares the verification models listed in \texttt{VerificationFolder.List}
against the previous-version baseline
(\fpath{C:\Work\Examples-Base\Verification}).
Solid lines are the current \mut\ release; dashed lines are the baseline.

Run \texttt{Tools/verify\_release.ps1} from the \mut\ source repository to
rebuild the batch, export the \texttt{BatchComparisonPlots.lay} frames, and
replace this placeholder with the comparison figures.
""",
        encoding="utf-8",
        newline="\n",
    )


_METHOD = r"""
Numeric status uses the ASCII volume-budget \texttt{IN - OUT} series, compared
record-by-record when both files list the same \texttt{TOTAL TIME} values.
\mfus\ often writes several budget dumps at the same time at a stress-period
boundary. Comparing by interpolated time would pair later dumps with the first
dump at that time. A cause is stated only when the series differ.
"""


def _status_phrase(status: str) -> str:
    return {
        "match": "No change",
        "differ": "Responses differ",
        "missing": "Budget files missing",
        "missing_current": "Current budget missing",
        "missing_base": "New example",
        "incomparable": "Could not compare",
        "not_run": "Not compared",
    }.get(status, status)


def _is_new_example(row: dict[str, object] | None) -> bool:
    return row is not None and str(row.get("status")) == "missing_base"


def _append_row_text(
    parts: list[str], row: dict[str, object], plotted: bool = True
) -> None:
    """Status line, plus a cause only when this model actually changed."""
    if _is_new_example(row):
        sentence = (
            "This verification example is new. "
            "There is no previous-version baseline"
        )
        if plotted:
            sentence += ", so the figure shows the current run only."
        else:
            sentence += "."
        parts.append(sentence)
        parts.append("")
        return
    parts.append(
        tex_escape(
            _status_phrase(str(row["status"])) + ". " + str(row.get("note", ""))
        )
    )
    parts.append("")
    if str(row.get("status")) == "match":
        return
    cause = row.get("cause")
    if isinstance(cause, str) and cause.strip():
        parts.append(tex_escape(cause))
        parts.append("")


def _summary_table(rows: list[dict[str, object]]) -> str:
    if not rows:
        return ""
    lines = [
        r"\begin{center}",
        r"\begin{tabular}{lll}",
        r"\hline",
        r"Model & Status & IN--OUT max $|$diff$|$ \\",
        r"\hline",
    ]
    for row in rows:
        folder = tex_escape(str(row.get("folder", "")))
        status = tex_escape(_status_phrase(str(row.get("status", ""))))
        diff = row.get("max_abs_diff")
        diff_s = f"{diff:.3g}" if isinstance(diff, float) else "---"
        lines.append(f"{folder} & {status} & {tex_escape(diff_s)} \\\\")
    lines.extend([r"\hline", r"\end{tabular}", r"\end{center}", ""])
    return "\n".join(lines)


def write_comparison_tex(
    tex_path: Path,
    imagery_dir: Path,
    frames: list[tuple[int, str]],
    exported: list[tuple[int, str, Path]],
    budget_rows: list[dict[str, object]],
    folders: list[str],
    current_version: str | None,
    base_version: str | None,
    export_note: str,
) -> Path:
    imagery_dir.mkdir(parents=True, exist_ok=True)
    png_by_number = {number: path for number, _name, path in exported}
    budget_by_folder = {
        str(row["folder"]).lower(): row for row in budget_rows if row.get("folder")
    }

    cur = current_version or "unknown"
    base = base_version or "unknown"
    parts: list[str] = [
        r"\section{Comparison results}",
        "This section reports the verification-model comparison for the current "
        r"\mut\ release against the previous-version baseline. "
        "Each figure is one frame from \\texttt{BatchComparisonPlots.lay}: "
        "solid lines are the current run, dashed lines are the baseline. "
        "Coincident lines mean the responses match.",
        "",
        f"Current volume-budget \\texttt{{MUTVersion}}: \\texttt{{{tex_escape(cur)}}}.",
        f"Baseline volume-budget \\texttt{{MUTVersion}}: \\texttt{{{tex_escape(base)}}}.",
        "",
    ]
    skip_note = export_note.strip().lower() in {
        "",
        "tecplot png export skipped",
    }
    if export_note and not skip_note:
        parts.append(_export_note_tex(export_note) + ".")
        parts.append("")
    parts.append(_METHOD.strip())
    parts.append("")
    parts.append(_summary_table(budget_rows))

    def append_frame(number: int, name: str, folder: str | None) -> None:
        row = budget_by_folder.get(folder.lower()) if folder else None
        png_src = png_by_number.get(number)
        stem = slug(name)
        if png_src is None:
            existing = imagery_dir / f"{stem}.png"
            if existing.is_file():
                png_src = existing
        plotted = bool(png_src and png_src.is_file())
        parts.append(r"\section{" + tex_escape(name) + "}")
        if row:
            _append_row_text(parts, row, plotted=plotted)
        if plotted and png_src is not None:
            dest = imagery_dir / f"{stem}.png"
            if png_src.resolve() != dest.resolve():
                shutil.copy2(png_src, dest)
            rel = f"verification/{stem}"
            if _is_new_example(row):
                caption = tex_escape(name) + ": current release."
            else:
                caption = tex_escape(name) + ": current release versus baseline."
            parts.append(r"\begin{figure}[htbp]")
            parts.append(r"  \centering")
            parts.append(rf"  \includegraphics[width=0.95\textwidth]{{{rel}}}")
            parts.append(rf"  \caption{{{caption}}}")
            parts.append(rf"  \label{{fig:verify-{stem}}}")
            parts.append(r"\end{figure}")
            parts.append(r"\clearpage")
            parts.append("")
        else:
            parts.append(
                "Tecplot PNG export was skipped or failed for this frame. "
                r"Open \texttt{BatchComparisonPlots.lay} in \tecplot\ 360 to inspect it."
            )
            parts.append("")

    grouped: dict[str, list[tuple[int, str]]] = {name.lower(): [] for name in folders}
    unmatched: list[tuple[int, str]] = []
    for number, name in frames:
        folder = match_folder(frame_folder_hint(name), folders)
        if folder is None:
            unmatched.append((number, name))
        else:
            grouped[folder.lower()].append((number, name))

    for folder in folders:
        group = grouped.get(folder.lower(), [])
        if group:
            for number, name in group:
                append_frame(number, name, folder)
            continue
        row = budget_by_folder.get(folder.lower())
        parts.append(r"\section{" + tex_escape(folder) + "}")
        if row:
            _append_row_text(parts, row, plotted=False)
        parts.append(
            r"\texttt{BatchComparisonPlots.lay} does not currently plot this model."
        )
        parts.append("")

    for number, name in unmatched:
        append_frame(number, name, None)

    tex_path.parent.mkdir(parents=True, exist_ok=True)
    tex_path.write_text("\n".join(parts).rstrip() + "\n", encoding="utf-8", newline="\n")
    return tex_path
