#!/usr/bin/env python3
"""Extract benchmark results and update readme.md."""

from __future__ import annotations

import math
import re
import sys
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, replace
from functools import reduce
from pathlib import Path

LANG_RE = re.compile(r"^[a-zA-Z]")
COLON_OR_NEWLINE_RE = re.compile(r"[:\n]")
PROCESSING_TIME_RE = re.compile(
    r"Processing time \(w/o IO\)[^0-9]*([\d.]+)\s?(ms|s|milliseconds)"
)

HO_NAMES = frozenset({"Julia HO", "D HO", "Rust HO", "Go HO"})
BASELINE_NAME = "x86-64 Assembly"

DISPLAY_NAMES = {
    "Julia HO": "_Julia HO_[^1]",
    "D HO": "_D HO_[^1]",
    "Rust HO": "_Rust HO_[^1]",
    "Go HO": "_Go HO_[^1]",
    "Inko": "Inko[^2]",
}

MULTI_CORE_HEADING = (
    "### Multicore Results\n"
    "\n"
    "| Language       | Time (5k posts) | 20k posts        | 60k posts        | Total     |\n"
    "| -------------- | --------------- | ---------------- | ---------------- | --------- | \n"
)

HIGHLY_OPTIMIZED_HEADING = (
    "### Highly Optimised Results\n"
    "\n"
    "| Language       | Time (5k posts) | 20k posts        | 60k posts        | Total     |\n"
    "| -------------- | --------------- | ---------------- | ---------------- | --------- | \n"
)

INFINITY = math.inf


@dataclass(frozen=True, slots=True)
class Time:
    time: float
    unit: str

    @property
    def millis(self) -> float:
        return self.time if self.unit == "ms" else self.time * 1000


@dataclass(frozen=True, slots=True, repr=False)
class Score:
    name: str
    processing_times: tuple[Time, ...] = ()

    def with_time(self, time: Time) -> Score:
        return replace(self, processing_times=(*self.processing_times, time))

    @property
    def avg_time_ms(self) -> float:
        if not self.processing_times:
            return INFINITY
        return sum(time.millis for time in self.processing_times) / len(
            self.processing_times
        )

    @property
    def avg_time_string(self) -> str:
        if self.avg_time_ms >= INFINITY:
            return "OOM"
        return format_duration(self.avg_time_ms)

    def __str__(self) -> str:
        return f"| {self.name} | {self.avg_time_string}  |"

    def __repr__(self) -> str:
        return str(self)


@dataclass(frozen=True, slots=True)
class ParseState:
    scores: Mapping[str, tuple[Score, ...]]
    current_lang: str | None = None


@dataclass(frozen=True, slots=True)
class ColumnMins:
    five_k: float
    twenty_k: float
    sixty_k: float


@dataclass(frozen=True, slots=True)
class RewriteState:
    should_replace: bool = False
    replaced: bool = False
    preserved_blockquotes: tuple[str, ...] = ()
    output: tuple[str, ...] = ()


def format_duration(milliseconds: float) -> str:
    if milliseconds < 1000:
        return f"{milliseconds:.2f} ms"
    return f"{milliseconds / 1000:.2f} s"


def parse_line(state: ParseState, line: str) -> ParseState:
    if LANG_RE.match(line):
        name = COLON_OR_NEWLINE_RE.sub("", line.strip())
        return ParseState(
            scores={
                **state.scores,
                name: (*state.scores.get(name, ()), Score(name=name)),
            },
            current_lang=name,
        )

    match = PROCESSING_TIME_RE.search(line)
    if match is None or state.current_lang is None:
        return state

    unit = "ms" if match.group(2) == "milliseconds" else match.group(2)
    time = Time(time=float(match.group(1).strip()), unit=unit)
    current_group = state.scores[state.current_lang]
    updated_group = (*current_group[:-1], current_group[-1].with_time(time))
    return replace(
        state,
        scores={**state.scores, state.current_lang: updated_group},
    )


def parse_results(lines: Sequence[str]) -> ParseState:
    return reduce(parse_line, lines, ParseState(scores={}))


def read_input_lines(input_path: Path) -> list[str]:
    if input_path.is_file():
        return input_path.read_text(encoding="utf-8").splitlines()

    markdown_files = sorted(
        path
        for path in input_path.iterdir()
        if path.is_file() and path.name.endswith(".md")
    )
    return [
        line
        for markdown_file in markdown_files
        for line in markdown_file.read_text(encoding="utf-8").splitlines()
    ]


def total_avg_time(group: tuple[Score, ...]) -> float:
    return sum(score.avg_time_ms for score in group)


def column_mins(groups: Iterable[tuple[Score, ...]]) -> ColumnMins:
    materialized = tuple(groups)
    return ColumnMins(
        five_k=min((group[0].avg_time_ms for group in materialized), default=INFINITY),
        twenty_k=min(
            (group[1].avg_time_ms for group in materialized), default=INFINITY
        ),
        sixty_k=min((group[2].avg_time_ms for group in materialized), default=INFINITY),
    )


def select_mins(
    name: str,
    single_mins: ColumnMins,
    concurrent_mins: ColumnMins,
    ho_mins: ColumnMins,
) -> ColumnMins:
    if "Concurrent" in name:
        return concurrent_mins
    if name in HO_NAMES:
        return ho_mins
    return single_mins


def format_time(score: Score, minimum: float, is_baseline: bool) -> str:
    formatted = score.avg_time_string
    if not is_baseline and score.avg_time_ms == minimum:
        return rf"$\textsf{{\color{{lightgreen}}{formatted}}}$"
    return formatted


def total_string(group: tuple[Score, ...]) -> str:
    if group[2].avg_time_string == "OOM":
        return "N/A"
    return format_duration(total_avg_time(group))


def row_string(group: tuple[Score, ...], mins: ColumnMins) -> str:
    original_name = group[0].name
    name = DISPLAY_NAMES.get(original_name, original_name)
    is_baseline = original_name == BASELINE_NAME
    columns = (
        format_time(group[0], mins.five_k, is_baseline),
        format_time(group[1], mins.twenty_k, is_baseline),
        format_time(group[2], mins.sixty_k, is_baseline),
    )
    return f"| {name} | {columns[0]} | {columns[1]} | {columns[2]} | {total_string(group)} |"


def render_rows(
    groups: Iterable[tuple[Score, ...]],
    single_mins: ColumnMins,
    concurrent_mins: ColumnMins,
    ho_mins: ColumnMins,
) -> str:
    rows = (
        row_string(
            group,
            select_mins(group[0].name, single_mins, concurrent_mins, ho_mins),
        )
        for group in groups
    )
    return "\n".join(rows) + "\n\n"


def render_tables(
    single_groups: Iterable[tuple[Score, ...]],
    concurrent_groups: Iterable[tuple[Score, ...]],
    ho_groups: Iterable[tuple[Score, ...]],
    single_mins: ColumnMins,
    concurrent_mins: ColumnMins,
    ho_mins: ColumnMins,
) -> str:
    return (
        render_rows(single_groups, single_mins, concurrent_mins, ho_mins)
        + MULTI_CORE_HEADING
        + render_rows(concurrent_groups, single_mins, concurrent_mins, ho_mins)
        + HIGHLY_OPTIMIZED_HEADING
        + render_rows(ho_groups, single_mins, concurrent_mins, ho_mins)
    )


def format_preserved_blockquotes(blockquotes: tuple[str, ...]) -> str:
    if not blockquotes:
        return ""
    return "\n".join(blockquotes) + "\n\n"


def rewrite_readme_lines(lines: Iterable[str], tables: str) -> str:
    def step(state: RewriteState, line: str) -> RewriteState:
        if state.replaced:
            return replace(state, output=(*state.output, line))

        if not state.should_replace:
            should_replace = line.startswith("| -----")
            return replace(
                state,
                should_replace=should_replace,
                output=(*state.output, line),
            )

        if "<details>" not in line.strip():
            preserved = (
                (*state.preserved_blockquotes, line)
                if line.lstrip().startswith(">")
                else state.preserved_blockquotes
            )
            return replace(state, preserved_blockquotes=preserved)

        replacement = (
            tables
            + format_preserved_blockquotes(state.preserved_blockquotes)
            + line
        )
        return RewriteState(
            should_replace=False,
            replaced=True,
            preserved_blockquotes=state.preserved_blockquotes,
            output=(*state.output, replacement),
        )

    final_state = reduce(step, lines, RewriteState())
    return "\n".join(final_state.output)


def dart_list_string(items: Iterable[str]) -> str:
    return "[" + ", ".join(items) + "]"


def run(argv: Sequence[str]) -> int:
    if not argv:
        print("Usage: extract <filename>")
        return 0

    filename = argv[0]
    input_path = Path(filename)

    if not input_path.is_file() and not input_path.is_dir():
        print(f"Results input not found or unsupported: {filename}", file=sys.stderr)
        return 1

    lines = read_input_lines(input_path)
    parse_state = parse_results(lines)
    parsed_scores = parse_state.scores

    sorted_groups = sorted(parsed_scores.values(), key=total_avg_time)

    if len(argv) > 1:
        for group in sorted_groups:
            print(list(group))

    multi_core_groups = tuple(
        group for group in sorted_groups if "Concurrent" in group[0].name
    )
    ho_groups = tuple(group for group in sorted_groups if group[0].name in HO_NAMES)
    single_groups = tuple(
        group
        for group in sorted_groups
        if "Concurrent" not in group[0].name and group[0].name not in HO_NAMES
    )

    if single_groups and len(single_groups[0]) != 3:
        for group in sorted_groups:
            print(list(group))
        print(
            f"{dart_list_string(lines)}\n\nEnough scores not found. "
            "Need 3 scores for each language to update readme.md - "
            f"{parse_state.current_lang}"
        )
        return 0

    highlight_groups = tuple(
        group for group in single_groups if group[0].name != BASELINE_NAME
    )
    single_mins = column_mins(highlight_groups)
    concurrent_mins = column_mins(multi_core_groups)
    ho_mins = column_mins(ho_groups)

    readme_path = input_path.parent / "readme.md"
    if not readme_path.is_file():
        print(f"{readme_path} not found")
        return 0

    readme_lines = readme_path.read_text(encoding="utf-8").splitlines()
    tables = render_tables(
        single_groups,
        multi_core_groups,
        ho_groups,
        single_mins,
        concurrent_mins,
        ho_mins,
    )
    new_readme_content = rewrite_readme_lines(readme_lines, tables)
    readme_path.write_text(new_readme_content, encoding="utf-8")
    return 0


def main() -> None:
    raise SystemExit(run(sys.argv[1:]))


if __name__ == "__main__":
    main()
