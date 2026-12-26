# -------------------------------- Targets --------------------------------
#
#   cli       build the command-line app (default)
#   ui        build the GTK app
#   test      run the test suite
#   clean     remove the built apps
#
#   deps      install system packages (brew, pacman or apt-get)
#   roswell   install roswell into .roswell
#   qlot      install qlot into .roswell, then install packages into .qlot

# ------------------------------- Platform --------------------------------

SUPPORTED := pacman apt-get brew
DETECTED  := $(shell for manager in $(SUPPORTED); do command -v $$manager; done | head -1)
PM        := $(notdir $(or $(DETECTED),unsupported))

OS   := $(shell uname -s | tr 'A-Z' 'a-z')
ARCH := $(subst aarch64,arm64,$(shell uname -m))

MACOS_LIB := $(CURDIR)/.lib

ifeq ($(OS),darwin)
BREW_OPT               := $(shell brew --prefix)/opt
export LD_LIBRARY_PATH := $(MACOS_LIB)
export CPATH           := $(BREW_OPT)/openblas/include
endif

# ---------------------------- System packages ----------------------------

BREW_PACKAGES   := git                            \
                   openssl@3                      \
                   fftw libtiff openblas          \
                   gtk4 gobject-introspection

PACMAN_PACKAGES := git                            \
                   base-devel openssl-3           \
                   fftw libtiff openblas          \
                   gtk4 gobject-introspection

APT_PACKAGES    := git curl build-essential       \
                   libssl-dev                     \
                   libfftw3-double3               \
                   libfftw3-single3 libtiff-dev   \
                   libopenblas-dev liblapacke-dev \
                   gir1.2-gtk-4.0                 \
                   libgirepository-1.0-1

# ---------------------------- Lisp toolchain -----------------------------

HEAP := 8192

ROSWELL_VERSION  := 26.10.119
ROSWELL_RELEASES := https://github.com/roswell/roswell/releases/download
ROSWELL_ARCHIVE  := $(ROSWELL_RELEASES)/v$(ROSWELL_VERSION)/roswell-$(ROSWELL_VERSION)-$(OS)-$(ARCH).tar.bz2

export ROSWELL_HOME   := $(CURDIR)/.roswell
export XDG_CACHE_HOME := $(ROSWELL_HOME)/cache

ROSWELL_PATH := $(ROSWELL_HOME)/ros
QLOT_PATH    := $(ROSWELL_HOME)/bin/qlot

RUN_QLOT := "$(ROSWELL_PATH)" "$(QLOT_PATH)"
RUN_ROS  := $(RUN_QLOT) exec "$(ROSWELL_PATH)" dynamic-space-size=$(HEAP)  -e '(sb-ext:disable-debugger)'

# --------------------------------- Build ---------------------------------

.PHONY: cli ui test clean deps roswell qlot deps-brew deps-pacman deps-apt-get deps-unsupported

cli: qlot
	$(RUN_ROS) -e '(asdf:make :slice2volume/cli)' -q

ui: qlot
	$(RUN_ROS) -e '(asdf:make :slice2volume/ui)' -q

test: qlot
	$(RUN_ROS) -l tests/ci.lisp

clean:
	rm -f cli/slice2volume-cli ui/slice2volume-ui

# --------------------------------- Setup ---------------------------------

roswell:
	mkdir -p "$(ROSWELL_HOME)"
	test  -x "$(ROSWELL_PATH)" || curl -fsSL "$(ROSWELL_ARCHIVE)" -o "$(ROSWELL_HOME)/roswell.tar.bz2"
	test  -x "$(ROSWELL_PATH)" ||  tar  -xjf "$(ROSWELL_HOME)/roswell.tar.bz2" -C "$(ROSWELL_HOME)" --strip-components 1

qlot: roswell
	test -x "$(QLOT_PATH)" || "$(ROSWELL_PATH)" install qlot
	DYLD_LIBRARY_PATH="$(MACOS_LIB)" $(RUN_QLOT) install

deps: deps-$(PM)

deps-brew:
	brew install --quiet $(BREW_PACKAGES)
	mkdir -p "$(MACOS_LIB)"
	ln -sf "$(BREW_OPT)/libtiff/lib/libtiff.6.dylib"      "$(MACOS_LIB)/libtiff.so.6"
	ln -sf "$(BREW_OPT)/openblas/lib/libopenblas.dylib"   "$(MACOS_LIB)/libopenblas.so"
	ln -sf "$(BREW_OPT)/openssl@3/lib/libssl.dylib"       "$(MACOS_LIB)/libssl.dylib"
	ln -sf "$(BREW_OPT)/openssl@3/lib/libcrypto.dylib"    "$(MACOS_LIB)/libcrypto.dylib"

deps-pacman:
	sudo pacman -S --needed --noconfirm $(PACMAN_PACKAGES)

deps-apt-get:
	sudo apt-get update
	sudo apt-get install -y $(APT_PACKAGES)

deps-unsupported:
	@echo "make: no supported package manager found (tried $(SUPPORTED))" >&2
	@exit 1
