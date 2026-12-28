# Makefile for emureader-fit-content.

EMACS ?= emacs
EMACS_BATCH = $(EMACS) -Q --batch
CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra
CFLAGS += -fPIC

PKG_CONFIG ?= pkg-config
MUPDF_CFLAGS ?= $(shell $(PKG_CONFIG) --cflags mupdf 2>/dev/null)
MUPDF_LIBS ?= $(shell $(PKG_CONFIG) --libs mupdf 2>/dev/null)

OS_NAME := $(shell uname)
ifeq ($(OS_NAME),Darwin)
  MODULE_SUFFIX := dylib
  PLATFORM_LDFLAGS := -dynamiclib
else
  MODULE_SUFFIX := $(if $(filter MINGW% MSYS% CYGWIN%,$(OS_NAME)),dll,so)
  PLATFORM_LDFLAGS := -shared
endif

LIBRARY := emureader-fit-content-dyn.$(MODULE_SUFFIX)
MODULE_SOURCE := emureader-fit-content-core.c

# Local development may keep an unpacked EmuReader checkout next to this
# package.  Packaged installations can override EMACS_LOAD_PATH.
EMUREADER_DIR ?= $(firstword $(wildcard ../emureader ../emureader-[0-9]*))
EMACS_LOAD_PATH ?= $(if $(EMUREADER_DIR),-L $(EMUREADER_DIR))
TEST_LOAD_PATH := -L . $(EMACS_LOAD_PATH)

.PHONY: all module compile checkdoc test gui-test check clean

all: module

module: $(LIBRARY)

$(LIBRARY): $(MODULE_SOURCE) emacs-module.h
	@if ! $(PKG_CONFIG) --exists mupdf 2>/dev/null && \
	    [ -z "$(MUPDF_CFLAGS)" ] && [ -z "$(MUPDF_LIBS)" ]; then \
	  echo "MuPDF development files not found (pkg-config --exists mupdf)." >&2; \
	  exit 1; \
	fi
	$(CC) $(CPPFLAGS) $(CFLAGS) $(MUPDF_CFLAGS) $(PLATFORM_LDFLAGS) \
	  -o $@.tmp $(MODULE_SOURCE) $(LDFLAGS) $(MUPDF_LIBS) -lm
	mv -f $@.tmp $@

compile: $(LIBRARY)
	$(EMACS_BATCH) $(TEST_LOAD_PATH) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile emureader-fit-content.el

checkdoc:
	$(EMACS_BATCH) $(TEST_LOAD_PATH) \
	  --eval '(progn (require (quote checkdoc)) (checkdoc-file "emureader-fit-content.el"))'

test: $(LIBRARY)
	$(EMACS_BATCH) $(TEST_LOAD_PATH) -l ert \
	  -l test/emureader-fit-content-tests.el \
	  -f ert-run-tests-batch-and-exit

gui-test: $(LIBRARY)
	$(EMACS) -Q $(TEST_LOAD_PATH) \
	  -l test/emureader-fit-content-gui-tests.el

check: compile checkdoc test

clean:
	rm -f $(LIBRARY) $(LIBRARY).tmp emureader-fit-content.elc test/*.elc
