#!/usr/bin/env python3
"""Split a textual Wolfram notebook at top-level Section cells.

The evaluated Community notebook contains large embedded rasters. Asking the
Wolfram parser to materialize the entire expression before pagination can take
far longer than exporting bounded sections. This splitter treats the notebook
as Wolfram source text, preserves every Cell and notebook option verbatim, and
writes independently valid Notebook expressions for sequential PDF export.
"""

from __future__ import annotations

import argparse
from pathlib import Path


def find_matching_brace(text: str, start: int) -> int:
    depth = 0
    in_string = False
    escaped = False
    comment_depth = 0
    index = start
    while index < len(text):
        pair = text[index : index + 2]
        char = text[index]
        if comment_depth:
            if pair == "(*":
                comment_depth += 1
                index += 2
                continue
            if pair == "*)":
                comment_depth -= 1
                index += 2
                continue
            index += 1
            continue
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue
        if pair == "(*":
            comment_depth = 1
            index += 2
            continue
        if char == '"':
            in_string = True
        elif char == "{":
            depth += 1
        elif char == "}":
            depth -= 1
            if depth == 0:
                return index
        index += 1
    raise ValueError("unmatched outer cell-list brace")


def split_top_level_cells(cell_text: str) -> list[str]:
    cells: list[str] = []
    start = 0
    square = curly = paren = 0
    in_string = False
    escaped = False
    comment_depth = 0
    index = 0
    while index < len(cell_text):
        pair = cell_text[index : index + 2]
        char = cell_text[index]
        if comment_depth:
            if pair == "(*":
                comment_depth += 1
                index += 2
                continue
            if pair == "*)":
                comment_depth -= 1
                index += 2
                continue
            index += 1
            continue
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue
        if pair == "(*":
            comment_depth = 1
            index += 2
            continue
        if char == '"':
            in_string = True
        elif char == "[":
            square += 1
        elif char == "]":
            square -= 1
        elif char == "{":
            curly += 1
        elif char == "}":
            curly -= 1
        elif char == "(":
            paren += 1
        elif char == ")":
            paren -= 1
        elif char == "," and square == 0 and curly == 0 and paren == 0:
            cell = cell_text[start:index].strip()
            if cell:
                cells.append(cell)
            start = index + 1
        index += 1
    final = cell_text[start:].strip()
    if final:
        cells.append(final)
    return cells


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("source", type=Path)
    parser.add_argument("output_directory", type=Path)
    parser.add_argument("--hero-image", type=Path)
    parser.add_argument("--single-chunk", action="store_true")
    arguments = parser.parse_args()

    text = arguments.source.read_text(encoding="utf-8")
    notebook_start = text.find("Notebook[")
    if notebook_start < 0:
        raise ValueError("source does not contain a Notebook expression")
    list_start = text.find("{", notebook_start + len("Notebook["))
    list_end = find_matching_brace(text, list_start)
    cells = split_top_level_cells(text[list_start + 1 : list_end])
    if not cells:
        raise ValueError("source notebook has no top-level cells")

    # The evaluated notebook stores the animation preview as a multi-megabyte
    # RasterBox. For printing only, replace that one stored raster with an
    # equivalent Import of the release PNG. The source notebook remains fully
    # evaluated and self-contained; the temporary print chunk becomes quick to
    # parse and renders the same hero frame.
    if arguments.hero_image:
        hero = arguments.hero_image.resolve()
        if not hero.is_file():
            raise ValueError(f"hero image does not exist: {hero}")
        wolfram_path = str(hero).replace("\\", "\\\\").replace('"', '\\"')
        replacement = (
            f'Cell[BoxData[ToBoxes[Import["{wolfram_path}"]]], "Output", '
            'ShowCellLabel -> False]'
        )
        candidates = [
            index for index, cell in enumerate(cells)
            if len(cell) > 1_000_000 and "RasterBox[NumericArray" in cell
        ]
        if len(candidates) != 1:
            raise ValueError(
                f"expected one large embedded hero raster, found {len(candidates)}"
            )
        cells[candidates[0]] = replacement

    if arguments.single_chunk:
        chunks = [cells]
    else:
        section_starts = [
            index for index, cell in enumerate(cells)
            if cell.startswith("Cell[") and '"Section"' in cell[:600]
        ]
        starts = sorted(set([0, *section_starts]))
        chunks = [
            cells[start:end]
            for start, end in zip(starts, starts[1:] + [len(cells)])
        ]

    # Everything after the outer cell list contains the original notebook
    # options and final closing bracket. It is copied byte-for-byte.
    suffix = text[list_end + 1 :]
    arguments.output_directory.mkdir(parents=True, exist_ok=True)
    for old in arguments.output_directory.glob("community-*.nb"):
        old.unlink()
    for index, chunk in enumerate(chunks, start=1):
        path = arguments.output_directory / f"community-{index:02d}.nb"
        path.write_text("Notebook[{" + ",\n".join(chunk) + "}" + suffix,
                        encoding="utf-8")
        print(f"{path}\t{len(chunk)} cells\t{path.stat().st_size} bytes", flush=True)
    print(f"Split {len(cells)} cells into {len(chunks)} notebook chunks", flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
