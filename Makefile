EMACS   ?= emacs
CONFIG  := $(abspath .)
SOURCES := early-init.el init.el $(wildcard modules/*.el) $(wildcard user-lisp/*.el)

.PHONY: run tty check clean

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

clean:
	@find . -name '*.elc' -not -path './var/*' -delete
