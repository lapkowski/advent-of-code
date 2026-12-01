GHC := ghc

all: day1

_build:
	mkdir -p _build

_build/%: src/%.hs _build
	$(GHC) -O2 -o $@ -outputdir _build $<

run_day1: _build/day1
	_build/day1

day1: _build/day1

run_day1_part2: _build/day1_part2
	_build/day1_part2

day1_part2: _build/day1_part2

.PHONY: day1 run_day1


