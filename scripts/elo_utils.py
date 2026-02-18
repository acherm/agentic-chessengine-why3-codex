#!/usr/bin/env python3
"""Utilities for parsing PGN match results and estimating Elo differences."""

from __future__ import annotations

import math
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable


TAG_RE = re.compile(r'^\[(\w+)\s+"(.*)"\]$')
RESULT_WIN_WHITE = "1-0"
RESULT_WIN_BLACK = "0-1"
RESULT_DRAW = "1/2-1/2"


@dataclass(slots=True)
class GameResult:
    white: str
    black: str
    result: str


@dataclass(slots=True)
class ScoreSummary:
    games: int
    wins: int
    losses: int
    draws: int
    score: float
    score_rate: float


@dataclass(slots=True)
class EloEstimate:
    elo_diff: float
    elo_diff_ci_low: float
    elo_diff_ci_high: float


def parse_pgn_headers(pgn_path: Path) -> list[GameResult]:
    """Parse only PGN headers, enough for result aggregation."""

    games: list[GameResult] = []
    current: dict[str, str] = {}
    in_headers = False

    for raw_line in pgn_path.read_text(encoding="utf-8", errors="replace").splitlines():
        line = raw_line.strip()
        if line.startswith("[") and line.endswith("]"):
            in_headers = True
            m = TAG_RE.match(line)
            if m:
                current[m.group(1)] = m.group(2)
            continue

        if in_headers and line == "":
            white = current.get("White")
            black = current.get("Black")
            result = current.get("Result")
            if white is not None and black is not None and result is not None:
                games.append(GameResult(white=white, black=black, result=result))
            current = {}
            in_headers = False

    return games


def _score_from_result(result: str, tested_is_white: bool) -> float | None:
    if result == RESULT_WIN_WHITE:
        return 1.0 if tested_is_white else 0.0
    if result == RESULT_WIN_BLACK:
        return 0.0 if tested_is_white else 1.0
    if result == RESULT_DRAW:
        return 0.5
    return None


def summarize_for_engine(games: Iterable[GameResult], engine_name: str) -> ScoreSummary:
    wins = losses = draws = 0
    score = 0.0
    n = 0

    for g in games:
        tested_is_white = g.white == engine_name
        tested_is_black = g.black == engine_name
        if not tested_is_white and not tested_is_black:
            continue

        s = _score_from_result(g.result, tested_is_white)
        if s is None:
            continue

        n += 1
        score += s
        if s == 1.0:
            wins += 1
        elif s == 0.5:
            draws += 1
        else:
            losses += 1

    score_rate = score / n if n > 0 else 0.0
    return ScoreSummary(
        games=n,
        wins=wins,
        losses=losses,
        draws=draws,
        score=score,
        score_rate=score_rate,
    )


def _elo_from_score_rate(p: float) -> float:
    if p <= 0.0:
        return float("-inf")
    if p >= 1.0:
        return float("inf")
    return -400.0 * math.log10((1.0 / p) - 1.0)


def estimate_elo_diff(samples: list[float], z: float = 1.96) -> EloEstimate:
    """Estimate Elo diff from per-game scores in {0, 0.5, 1}.

    Uses Laplace smoothing to avoid infinite Elo for tiny samples (e.g., 0/6),
    then a normal approximation in score space and transformation to Elo.
    """

    if not samples:
        return EloEstimate(float("nan"), float("nan"), float("nan"))

    n = len(samples)
    score_sum = sum(samples)
    p = (score_sum + 1.0) / (n + 2.0)
    variance = max(0.0, p * (1.0 - p))
    se = math.sqrt(variance / (n + 2.0))

    low_p = max(1e-6, p - z * se)
    high_p = min(1.0 - 1e-6, p + z * se)

    return EloEstimate(
        elo_diff=_elo_from_score_rate(p),
        elo_diff_ci_low=_elo_from_score_rate(low_p),
        elo_diff_ci_high=_elo_from_score_rate(high_p),
    )


def score_samples(games: Iterable[GameResult], engine_name: str) -> list[float]:
    values: list[float] = []
    for g in games:
        tested_is_white = g.white == engine_name
        tested_is_black = g.black == engine_name
        if not tested_is_white and not tested_is_black:
            continue
        s = _score_from_result(g.result, tested_is_white)
        if s is not None:
            values.append(s)
    return values
