EMACS   ?= emacs
CONFIG  := $(abspath .)
SOURCES := early-init.el init.el $(wildcard modules/*.el) $(wildcard user-lisp/*.el) $(wildcard bench/*.el) $(wildcard test/*.el)

BENCH_DATA := $(CONFIG)/var/bench
REPO       ?= $(CONFIG)

.PHONY: run tty check clean bench bench-data test-channels

run:
	$(EMACS) --init-directory=$(CONFIG) --debug-init

tty:
	$(EMACS) -nw --init-directory=$(CONFIG) --debug-init

# Loads early-init.el and activates installed packages, as a real
# startup does, so the modules compile against their definitions.
# Packages are never installed here: run Emacs once to install them.
# Byte-code goes to a temporary directory: an .elc left next to its
# source would be loaded instead of it, with installs compiled out.
# No stdin: a package that prompts while loading fails instead of hanging.
check:
	@out=$$(mktemp -d); \
	$(EMACS) -Q --batch -L modules -L user-lisp \
	  --eval '(setq user-emacs-directory "$(CONFIG)/")' \
	  -l early-init.el \
	  --eval '(package-activate-all)' \
	  --eval '(setq use-package-ensure-function (quote ignore))' \
	  --eval "(setq byte-compile-dest-file-function (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\") \"$$out\")))" \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SOURCES) </dev/null; \
	status=$$?; rm -rf "$$out"; exit $$status

# Variants are compared by passing SETUP='(setq ...)'; see bench/run.
bench: bench-data
	@bench/run startup
	@bench/run open-files $(REPO)
	@bench/run scroll $(BENCH_DATA)/large.c
	@bench/run long-line $(BENCH_DATA)/long-line.json

bench-data: $(BENCH_DATA)/large.c $(BENCH_DATA)/long-line.json

# About 3.5 MB of C, and 1 MB of minified JSON on a single line.
$(BENCH_DATA)/large.c:
	@mkdir -p $(@D)
	@awk 'BEGIN { for (i = 0; i < 50000; i++) \
	  printf "static int fn_%d(int x) { return x * %d + (x >> 3); /* note */ }\n", i, i }' >$@

$(BENCH_DATA)/long-line.json:
	@mkdir -p $(@D)
	@awk 'BEGIN { printf "["; for (i = 0; i < 25000; i++) \
	  printf "%s{\"id\":%d,\"name\":\"item-%d\",\"ok\":true}", (i ? "," : ""), i, i; print "]" }' >$@

clean:
	@find . -name '*.elc' -not -path './var/*' -delete

# Installs and checks the packages on both channels in throwaway configs.
test-channels:
	@test/channels
