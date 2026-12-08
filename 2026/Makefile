GHC := ghc

all: day1 day1_part2 day2 day2_part2 day3 day3_part2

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

run_day2: _build/day2
	_build/day2

day2: _build/day2

run_day2_part2: _build/day2_part2
	_build/day2_part2

day2_part2: _build/day2_part2

run_day3: _build/day3
	_build/day3

day3: _build/day3

run_day3_part2: _build/day3_part2
	_build/day3_part2

day3_part2: _build/day3_part2

run_day4: _build/day4
	_build/day4

day4: _build/day4

run_day4_part2: _build/day4_part2
	_build/day4_part2

day4_part2: _build/day4_part2

.PHONY: clean all day1 run_day1 day1_part2 run_day1_part2 day2 run_day2 day2_part2 run_day2_part2 day3 run_day3 day3_part2 run_day3_part2 day4 run_day4 day4_part2 run_day4_part2

clean:
	rm -rf _build
