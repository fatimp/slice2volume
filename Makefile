# Build and test slice2volume. The first build runs ./setup.sh to install the
# dependencies; `make setup` runs it again.

QLOT     := $(shell command -v qlot || echo $(HOME)/.qlot/bin/qlot)
RUN_LISP := "$(QLOT)" exec sbcl --noinform --non-interactive

# macOS: Homebrew's headers and libraries are outside the default search
# paths, and two dependencies (cl-libtiff, entzauberte-matrices) only know
# Linux library names. Point the C compiler and CFFI at Homebrew, and give
# those two libraries their Linux names.
ifeq ($(shell uname -s),Darwin)
BREW := $(shell brew --prefix 2>/dev/null)
ifeq ($(BREW),)
$(error Homebrew not found on PATH, see ./setup.sh)
endif
LINUX_NAMES  := .qlot/macos-lib
export CPATH := $(BREW)/opt/openblas/include$(if $(CPATH),:$(CPATH))
RUN_LISP     += --eval '(asdf:load-system :cffi)' \
                --eval '(setf cffi:*foreign-library-directories* (list "$(CURDIR)/$(LINUX_NAMES)/" "$(BREW)/lib/"))'
PREREQS      := $(LINUX_NAMES)
endif

.PHONY: all setup cli ui test clean

all: cli ui

setup:
	./setup.sh

cli: .qlot $(PREREQS)
	$(RUN_LISP) --eval '(asdf:make :slice2volume/cli)'

ui: .qlot $(PREREQS)
	$(RUN_LISP) --eval '(asdf:make :slice2volume/ui)'

test: .qlot $(PREREQS)
	$(RUN_LISP) --load tests/ci.lisp

clean:
	rm -f cli/slice2volume-cli ui/slice2volume-ui

.qlot:
	./setup.sh

$(LINUX_NAMES):
	mkdir -p "$@"
	ln -sf "$(BREW)/opt/libtiff/lib/libtiff.6.dylib" "$@/libtiff.so.6"
	ln -sf "$(BREW)/opt/openblas/lib/libopenblas.dylib" "$@/libopenblas.so"
