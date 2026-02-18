#!/usr/bin/env python3
"""Estimate Elo difference for one PGN match file."""

from __future__ import annotations

import argparse
import json
from dataclasses import asdict
from pathlib import Path

from elo_utils import estimate_elo_diff, parse_pgn_headers, score_samples, summarize_for_engine


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pgn", required=True)
    parser.add_argument("--engine-name", required=True)
    parser.add_argument("--opponent-rating", type=float, required=True)
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args()

    pgn_path = Path(args.pgn)
    games = parse_pgn_headers(pgn_path)
    summary = summarize_for_engine(games, args.engine_name)
    elo = estimate_elo_diff(score_samples(games, args.engine_name))

    payload = {
        "pgn": str(pgn_path),
        "engine": args.engine_name,
        **asdict(summary),
        **asdict(elo),
        "estimated_rating": args.opponent_rating + elo.elo_diff,
        "estimated_rating_ci_low": args.opponent_rating + elo.elo_diff_ci_low,
        "estimated_rating_ci_high": args.opponent_rating + elo.elo_diff_ci_high,
    }

    if args.json:
        print(json.dumps(payload, indent=2))
    else:
        print(f"PGN: {payload['pgn']}")
        print(f"Engine: {payload['engine']}")
        print(f"W-L-D: {payload['wins']}-{payload['losses']}-{payload['draws']}")
        print(f"Score rate: {payload['score_rate']:.3f}")
        print(f"Elo diff: {payload['elo_diff']:.1f}")
        print(f"Estimated rating: {payload['estimated_rating']:.1f}")
        print(
            f"95% CI: [{payload['estimated_rating_ci_low']:.1f}, "
            f"{payload['estimated_rating_ci_high']:.1f}]"
        )

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
