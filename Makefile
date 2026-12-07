# Offline rendering shortcuts: `make <example>` dumps the example's
# primitive stream and renders it to output/<example>.png (the "dump"
# subcommand in app/Main.hs plus tools/render.py). Targets are extracted
# from the examples list in src/HLOGO/Examples.hs, so a new example gets
# its `make <name>` target automatically.

# The grep pattern's parentheses would unbalance make's own $(shell ...)
# parser; hiding the command in a variable keeps them out of the parser.
EXTRACT = grep -oP '^\s*[,\[]\s*\("\K\w+(?=",)' src/HLOGO/Examples.hs
EXAMPLES := $(shell $(EXTRACT))

.PHONY: $(EXAMPLES) list clean

# Both steps always run: the dump is a snapshot of the program's output,
# so skipping it after a Haskell edit would render stale data.
# SIZE sets the square canvas side in px (even, default 800) and ZOOM an
# integer output magnification (default 1) — both always passed, so ZOOM
# never lands in SIZE's positional slot:
# make automata SIZE=400
# make mesh SIZE=100 ZOOM=8
SIZE ?= 800
ZOOM ?= 1
$(EXAMPLES): %:
	@mkdir -p output
	stack run -- dump $@ output/$@.txt
	python3 tools/render.py output/$@.txt output/$@.png $(SIZE) $(ZOOM)

.DEFAULT_GOAL := list
list:
	@echo "usage: make <example> [SIZE=<even px>] [ZOOM=<int>]   — render output/<example>.png"
	@echo "       make clean                        — remove output/*.txt output/*.png"
	@echo "available examples:"
	@stack run -- list

clean:
	rm -f output/*.txt output/*.png
