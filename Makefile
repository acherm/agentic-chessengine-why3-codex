.PHONY: pycheck smoke-benchmark why3-check build-uci uci-smoke elo-quick

pycheck:
	python3 -m py_compile scripts/elo_utils.py scripts/run_elo_benchmark.py scripts/estimate_elo_from_pgn.py

smoke-benchmark:
	python3 scripts/run_elo_benchmark.py \
		--engine-name test-sf1300 \
		--engine-cmd /opt/homebrew/bin/stockfish \
		--engine-option UCI_LimitStrength=true \
		--engine-option UCI_Elo=1300 \
		--levels 1320 \
		--games-per-level 2 \
		--tc st=0.1 \
		--tag smoke

build-uci:
	./scripts/build_whyml_uci.sh

uci-smoke: build-uci
	printf "uci\nisready\nposition startpos\ngo depth 1\nquit\n" | ./build/whyml_uci_engine

elo-quick: build-uci
	python3 scripts/run_elo_benchmark.py \
		--engine-name whyml-uci \
		--engine-cmd ./build/whyml_uci_engine \
		--levels 1320,1500 \
		--games-per-level 12 \
		--tc st=0.1 \
		--tag whyml-quick

why3-check:
	@WHY3_BIN="$$(command -v why3 2>/dev/null || true)"; \
	if [ -z "$$WHY3_BIN" ] && [ -x "$$HOME/.opam/chess-rocq-flambda/bin/why3" ]; then \
		WHY3_BIN="$$HOME/.opam/chess-rocq-flambda/bin/why3"; \
	fi; \
	if [ -z "$$WHY3_BIN" ] && command -v opam >/dev/null 2>&1; then \
		OPAM_BIN="$$(opam var bin 2>/dev/null || true)"; \
		if [ -n "$$OPAM_BIN" ] && [ -x "$$OPAM_BIN/why3" ]; then \
			WHY3_BIN="$$OPAM_BIN/why3"; \
		fi; \
	fi; \
	if [ -n "$$WHY3_BIN" ]; then \
		echo "Running Why3 smoke checks with $$WHY3_BIN"; \
		"$$WHY3_BIN" prove --type-only src/whyml/engine.mlw; \
	else \
		echo "why3 is not installed (or not discoverable)"; \
		exit 1; \
	fi
