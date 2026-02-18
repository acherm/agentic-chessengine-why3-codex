#!/usr/bin/env python3
"""Run engine-vs-engine matches with cutechess-cli and estimate Elo."""

from __future__ import annotations

import argparse
import json
import re
import shutil
import subprocess
import sys
from dataclasses import asdict
from datetime import datetime
from pathlib import Path

from elo_utils import estimate_elo_diff, parse_pgn_headers, score_samples, summarize_for_engine


def _normalize_option(opt: str) -> str:
    opt = opt.strip()
    if opt.startswith("option."):
        return opt
    return f"option.{opt}"


def _run_command(cmd: list[str], cwd: Path) -> None:
    print("$", " ".join(cmd))
    proc = subprocess.Popen(
        cmd,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        bufsize=1,
    )
    assert proc.stdout is not None
    for line in proc.stdout:
        print(line, end="")
    rc = proc.wait()
    if rc != 0:
        raise RuntimeError(f"Command failed with exit code {rc}")


def _detect_uci_elo_bounds(engine_cmd: str) -> tuple[int, int] | None:
    """Return (min_elo, max_elo) if UCI_Elo bounds are exposed by the engine."""

    proc = subprocess.run(
        [engine_cmd],
        input="uci\nquit\n",
        capture_output=True,
        text=True,
        timeout=10,
        check=False,
    )
    out = (proc.stdout or "") + "\n" + (proc.stderr or "")
    m = re.search(r"option name UCI_Elo .* min (\d+) max (\d+)", out)
    if not m:
        return None
    return int(m.group(1)), int(m.group(2))


def _build_cutechess_cmd(
    engine_name: str,
    engine_cmd: str,
    engine_options: list[str],
    opponent_name: str,
    stockfish_cmd: str,
    stockfish_elo: int,
    stockfish_options: list[str],
    tc: str,
    games: int,
    concurrency: int,
    pgn_out: Path,
    disable_draw_adjudication: bool,
    disable_resign_adjudication: bool,
) -> list[str]:
    each_arg = tc if "=" in tc else f"tc={tc}"

    cmd: list[str] = [
        "cutechess-cli",
        "-engine",
        f"name={engine_name}",
        f"cmd={engine_cmd}",
        "proto=uci",
    ]
    cmd.extend(_normalize_option(o) for o in engine_options)

    cmd.extend(
        [
            "-engine",
            f"name={opponent_name}",
            f"cmd={stockfish_cmd}",
            "proto=uci",
            "option.UCI_LimitStrength=true",
            f"option.UCI_Elo={stockfish_elo}",
        ]
    )
    cmd.extend(_normalize_option(o) for o in stockfish_options)

    cmd.extend(
        [
            "-each",
            each_arg,
            "-games",
            str(games),
            "-repeat",
            "-recover",
            "-concurrency",
            str(concurrency),
        ]
    )

    if not disable_draw_adjudication:
        cmd.extend(["-draw", "movenumber=60", "movecount=8", "score=10"])
    if not disable_resign_adjudication:
        cmd.extend(["-resign", "movecount=3", "score=900"])

    cmd.extend(["-pgnout", str(pgn_out), "fi"])
    return cmd


def _weighted_average(rows: list[dict]) -> dict:
    weighted_sum = 0.0
    weighted_low = 0.0
    weighted_high = 0.0
    total_games = 0

    for r in rows:
        n = int(r["games"])
        if n <= 0:
            continue
        total_games += n
        weighted_sum += n * float(r["estimated_rating"])
        weighted_low += n * float(r["estimated_rating_ci_low"])
        weighted_high += n * float(r["estimated_rating_ci_high"])

    if total_games == 0:
        return {
            "games": 0,
            "estimated_rating": float("nan"),
            "estimated_rating_ci_low": float("nan"),
            "estimated_rating_ci_high": float("nan"),
        }

    return {
        "games": total_games,
        "estimated_rating": weighted_sum / total_games,
        "estimated_rating_ci_low": weighted_low / total_games,
        "estimated_rating_ci_high": weighted_high / total_games,
    }


def _parse_levels(raw: str) -> list[int]:
    levels = []
    for chunk in raw.split(","):
        chunk = chunk.strip()
        if not chunk:
            continue
        levels.append(int(chunk))
    if not levels:
        raise ValueError("No Stockfish levels were provided")
    return levels


def _normalize_levels(levels: list[int], bounds: tuple[int, int] | None) -> list[int]:
    if bounds is None:
        return levels

    min_elo, max_elo = bounds
    adjusted: list[int] = []
    for lv in levels:
        clamped = max(min_elo, min(max_elo, lv))
        if clamped != lv:
            print(
                f"Requested level {lv} is outside UCI_Elo bounds [{min_elo}, {max_elo}], "
                f"using {clamped} instead."
            )
        adjusted.append(clamped)

    deduped: list[int] = []
    seen: set[int] = set()
    for lv in adjusted:
        if lv not in seen:
            deduped.append(lv)
            seen.add(lv)
    return deduped


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--engine-name", default="whyml-engine")
    parser.add_argument("--engine-cmd", required=True)
    parser.add_argument("--engine-option", action="append", default=[])

    parser.add_argument("--stockfish-cmd", default=shutil.which("stockfish") or "stockfish")
    parser.add_argument("--stockfish-option", action="append", default=["Threads=1", "Hash=16"])
    parser.add_argument("--levels", default="1320,1500,1700")

    parser.add_argument("--games-per-level", type=int, default=24)
    parser.add_argument("--tc", default="40/15+0.05")
    parser.add_argument("--concurrency", type=int, default=1)
    parser.add_argument("--disable-draw-adjudication", action="store_true")
    parser.add_argument("--disable-resign-adjudication", action="store_true")
    parser.add_argument("--out-dir", default="results")
    parser.add_argument("--tag", default="")
    parser.add_argument("--skip-existing", action="store_true")

    args = parser.parse_args()

    if shutil.which("cutechess-cli") is None:
        raise RuntimeError("cutechess-cli not found in PATH")

    if args.games_per_level <= 0:
        raise ValueError("--games-per-level must be > 0")

    games_per_level = args.games_per_level
    if games_per_level % 2 != 0:
        games_per_level += 1
        print(f"Adjusted games per level to {games_per_level} to keep color balance.")

    levels = _parse_levels(args.levels)
    bounds = _detect_uci_elo_bounds(args.stockfish_cmd)
    levels = _normalize_levels(levels, bounds)
    timestamp = datetime.now().strftime("%Y%m%d-%H%M%S")

    out_dir = Path(args.out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    rows: list[dict] = []

    for level in levels:
        opponent_name = f"sf-{level}"
        suffix = f"-{args.tag}" if args.tag else ""
        pgn_path = out_dir / f"{timestamp}{suffix}-{args.engine_name}-vs-{opponent_name}.pgn"

        if pgn_path.exists() and args.skip_existing:
            print(f"Skipping existing match file: {pgn_path}")
        else:
            cmd = _build_cutechess_cmd(
                engine_name=args.engine_name,
                engine_cmd=args.engine_cmd,
                engine_options=args.engine_option,
                opponent_name=opponent_name,
                stockfish_cmd=args.stockfish_cmd,
                stockfish_elo=level,
                stockfish_options=args.stockfish_option,
                tc=args.tc,
                games=games_per_level,
                concurrency=args.concurrency,
                pgn_out=pgn_path,
                disable_draw_adjudication=args.disable_draw_adjudication,
                disable_resign_adjudication=args.disable_resign_adjudication,
            )
            _run_command(cmd, cwd=Path.cwd())

        games = parse_pgn_headers(pgn_path)
        summary = summarize_for_engine(games, args.engine_name)
        samples = score_samples(games, args.engine_name)
        elo = estimate_elo_diff(samples)

        row = {
            "opponent": opponent_name,
            "opponent_rating": level,
            **asdict(summary),
            **asdict(elo),
            "estimated_rating": level + elo.elo_diff,
            "estimated_rating_ci_low": level + elo.elo_diff_ci_low,
            "estimated_rating_ci_high": level + elo.elo_diff_ci_high,
            "pgn": str(pgn_path),
        }
        rows.append(row)

        print(
            f"[{opponent_name}] {summary.wins}-{summary.losses}-{summary.draws}"
            f" score={summary.score_rate:.3f}"
            f" elo_diff={elo.elo_diff:.1f}"
            f" est_rating={row['estimated_rating']:.1f}"
        )

    overall = _weighted_average(rows)
    payload = {
        "engine_name": args.engine_name,
        "engine_cmd": args.engine_cmd,
        "tc": args.tc,
        "games_per_level": games_per_level,
        "levels": levels,
        "rows": rows,
        "overall": overall,
        "generated_at": datetime.now().isoformat(timespec="seconds"),
    }

    json_path = out_dir / f"{timestamp}{('-' + args.tag) if args.tag else ''}-summary.json"
    json_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")

    md_lines = [
        "# Elo Benchmark Summary",
        "",
        f"- Engine: `{args.engine_name}`",
        f"- Command: `{args.engine_cmd}`",
        f"- Time control: `{args.tc}`",
        f"- Games per level: `{games_per_level}`",
        "",
        "| Opponent | Opp Elo | W-L-D | Score | Elo diff | Est Elo | 95% CI |",
        "|---|---:|---:|---:|---:|---:|---:|",
    ]

    for r in rows:
        md_lines.append(
            "| {op} | {opp} | {w}-{l}-{d} | {s:.3f} | {ed:.1f} | {er:.1f} | [{lo:.1f}, {hi:.1f}] |".format(
                op=r["opponent"],
                opp=r["opponent_rating"],
                w=r["wins"],
                l=r["losses"],
                d=r["draws"],
                s=r["score_rate"],
                ed=r["elo_diff"],
                er=r["estimated_rating"],
                lo=r["estimated_rating_ci_low"],
                hi=r["estimated_rating_ci_high"],
            )
        )

    md_lines.extend(
        [
            "",
            "## Overall (weighted by games)",
            "",
            "- Total games: `{}`".format(overall["games"]),
            "- Estimated rating: `{:.1f}`".format(overall["estimated_rating"]),
            "- 95% CI: `[{:.1f}, {:.1f}]`".format(
                overall["estimated_rating_ci_low"],
                overall["estimated_rating_ci_high"],
            ),
            "",
            "This estimate is approximate and anchored to Stockfish's `UCI_Elo` levels.",
        ]
    )

    md_path = out_dir / f"{timestamp}{('-' + args.tag) if args.tag else ''}-summary.md"
    md_path.write_text("\n".join(md_lines), encoding="utf-8")

    print(f"\nWrote JSON summary: {json_path}")
    print(f"Wrote Markdown summary: {md_path}")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
