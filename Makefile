# Builds the core library into build/ and runs its tests.
# Only needs chicken-bin and libchicken-dev; no eggs are used.

BUILD := build
# On Windows every program is linked with the manifest's resource, which makes
# the C runtime take UTF-8 paths (windows.mk builds it); on Linux, nothing.
RES   := $(if $(filter Windows_NT,$(OS)),railjoiner-res.obj)
RES_DEP := $(addprefix $(BUILD)/,$(RES))
EXE   := $(if $(filter Windows_NT,$(OS)),.exe)
# A static unit's object: csc on MinGW finds one only as .obj.
O     := $(if $(filter Windows_NT,$(OS)),obj,o)

# Each module is compiled as a static unit, and every program links them
# and Chicken's runtime into itself (csc -static, which finds a module's
# object from the .link file beside it): one file to run, needing no
# Chicken installed and no repository path.
MODS  := sexp node model geometry cornu sketch elevation xtc json standards edit \
         layout venue pdf print checks xtc-out settings library dxf part version markdown help session
OBJS  := $(MODS:%=$(BUILD)/rj-%.$(O))

# The commit built, for the About box and --version: build/commit is
# rewritten only when it changes, so a build that changes nothing else
# relinks nothing. Empty outside git.
COMMIT := $(shell git describe --always --dirty --abbrev=7 --exclude='*' 2>/dev/null)
$(shell mkdir -p $(BUILD); [ -f $(BUILD)/commit ] && [ "$$(cat $(BUILD)/commit)" = "$(COMMIT)" ] || echo "$(COMMIT)" > $(BUILD)/commit)

all: $(OBJS)

$(BUILD)/rj-sexp.$(O): src/sexp.scm
$(BUILD)/rj-node.$(O): src/node.scm
$(BUILD)/rj-model.$(O): src/model.scm $(BUILD)/rj-sexp.import.scm $(BUILD)/rj-node.import.scm
$(BUILD)/rj-geometry.$(O): src/geometry.scm $(BUILD)/rj-node.import.scm
$(BUILD)/rj-cornu.$(O): src/cornu.scm
$(BUILD)/rj-sketch.$(O): src/sketch.scm $(BUILD)/rj-sexp.import.scm
$(BUILD)/rj-xtc.$(O): src/xtc.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm $(BUILD)/rj-cornu.import.scm $(BUILD)/rj-elevation.import.scm
$(BUILD)/rj-settings.$(O): src/settings.scm $(BUILD)/rj-sexp.import.scm
$(BUILD)/rj-library.$(O): src/library.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-xtc.import.scm $(BUILD)/rj-node.import.scm
$(BUILD)/rj-json.$(O): src/json.scm $(BUILD)/rj-sexp.import.scm
$(BUILD)/rj-standards.$(O): src/standards.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm
$(BUILD)/rj-elevation.$(O): src/elevation.scm
$(BUILD)/rj-edit.$(O): src/edit.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm \
  $(BUILD)/rj-cornu.import.scm $(BUILD)/rj-sketch.import.scm $(BUILD)/rj-elevation.import.scm
$(BUILD)/rj-layout.$(O): src/layout.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm
$(BUILD)/rj-venue.$(O): src/venue.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm
$(BUILD)/rj-pdf.$(O): src/pdf.scm $(BUILD)/rj-sexp.import.scm
$(BUILD)/rj-print.$(O): src/print.scm $(BUILD)/rj-layout.import.scm $(BUILD)/rj-venue.import.scm $(BUILD)/rj-pdf.import.scm \
  $(BUILD)/rj-checks.import.scm
$(BUILD)/rj-xtc-out.$(O): src/xtc-out.scm $(BUILD)/rj-xtc.import.scm $(BUILD)/rj-layout.import.scm $(BUILD)/rj-venue.import.scm $(BUILD)/rj-print.import.scm
$(BUILD)/rj-part.$(O): src/part.scm $(BUILD)/rj-edit.import.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm
$(BUILD)/rj-dxf.$(O): src/dxf.scm $(BUILD)/rj-sexp.import.scm $(BUILD)/rj-model.import.scm $(BUILD)/rj-geometry.import.scm
$(BUILD)/rj-checks.$(O): src/checks.scm $(BUILD)/rj-layout.import.scm $(BUILD)/rj-venue.import.scm
$(BUILD)/rj-session.$(O): src/session.scm $(BUILD)/rj-edit.import.scm $(BUILD)/rj-json.import.scm \
  $(BUILD)/rj-standards.import.scm $(BUILD)/rj-xtc.import.scm $(BUILD)/rj-layout.import.scm $(BUILD)/rj-venue.import.scm $(BUILD)/rj-print.import.scm \
  $(BUILD)/rj-checks.import.scm $(BUILD)/rj-xtc-out.import.scm $(BUILD)/rj-dxf.import.scm $(BUILD)/rj-settings.import.scm \
  $(BUILD)/rj-library.import.scm $(BUILD)/rj-part.import.scm | $(BUILD)/rj-version.$(O) $(BUILD)/rj-help.$(O)
# Only their imports are needed first: a new commit, or a page of the manual
# changed, relinks the programs but need not recompile the session. Touch
# src/session.scm if their exports change.
$(BUILD)/rj-version.$(O): src/version.scm VERSION LICENSE third_party/chicken/LICENSE \
  third_party/webview/LICENSE third_party/mingw-w64/COPYING.MinGW-w64-runtime.txt \
  third_party/mingw-w64/winpthreads-COPYING $(BUILD)/commit
$(BUILD)/rj-markdown.$(O): src/markdown.scm
$(BUILD)/rj-help.$(O): src/help.scm $(BUILD)/rj-markdown.import.scm VERSION \
  $(wildcard docs/manual/*.md docs/manual/images/*.png)

# A module is compiled again when what another exports changes, not for every
# change to it: Chicken leaves the import file alone when it would be the same.
$(BUILD)/%.import.scm: $(BUILD)/%.$(O) ;

$(BUILD)/%.$(O):
	@mkdir -p $(BUILD)
	cd $(BUILD) && csc -c -static -unit $* -J -O2 -d1 ../$< -o $*.$(O)

# The same modules as shared libraries, only for trying things in csi, from
# build/ with CHICKEN_REPOSITORY_PATH set to .:libs and Chicken's own
# repository. The programs never use them. They are made in a folder of
# their own: csc's passing object for rj-x.so is rj-x.o, removed after,
# which here would be the static unit's.
REPO  := $(shell chicken-install -repository)
libs: $(MODS:%=$(BUILD)/libs/rj-%.so)
$(BUILD)/libs/rj-%.so: $(BUILD)/rj-%.$(O)
	@mkdir -p $(BUILD)/libs
	cd $(BUILD)/libs && CHICKEN_REPOSITORY_PATH="..:$(REPO)" csc -s -O2 -d1 ../../src/$*.scm -o rj-$*.so

test: $(OBJS) $(RES_DEP)
	cd $(BUILD) && csc -static -O1 -d1 ../tests/run.scm $(RES) -o run-tests$(EXE)
	cd $(BUILD) && RJ_FIXTURES=../tests/data ./run-tests$(EXE)

ifeq ($(OS),Windows_NT)
include windows.mk
else
# The window needs libgtk-4-dev and libwebkitgtk-6.0-dev. Without the second,
# point WK_ROOT at an unpacked copy of its .deb files. These are worked out
# only when used (=, not :=), so other targets need no pkg-config.
WEBVIEW := ../third_party/webview/core/include
WK_ROOT ?=
LIBDIR   = /usr/lib/$(shell gcc -print-multiarch)
UI_CFLAGS = -I$(WEBVIEW) $(shell pkg-config --cflags gtk4 glib-2.0) \
  -I$(WK_ROOT)/usr/include/webkitgtk-6.0 -I$(WK_ROOT)/usr/include/libsoup-3.0
UI_LIBS = $(LIBDIR)/libwebkitgtk-6.0.so.4 $(LIBDIR)/libjavascriptcoregtk-6.0.so.1 \
  $(LIBDIR)/libsoup-3.0.so.0 $(shell pkg-config --libs gtk4 glib-2.0) -ldl -lstdc++

app: $(BUILD)/railjoiner

$(BUILD)/webview_impl.o: app/webview_impl.cc
	@mkdir -p $(BUILD)
	cd $(BUILD) && g++ -std=c++14 -O2 -c ../app/webview_impl.cc -o webview_impl.o \
	  $(UI_CFLAGS) -DWEBVIEW_STATIC -DWEBVIEW_GTK

$(BUILD)/dialogs.o: app/dialogs.c
	@mkdir -p $(BUILD)
	cd $(BUILD) && gcc -O2 -c ../app/dialogs.c -o dialogs.o $(UI_CFLAGS) -DWEBVIEW_STATIC

$(BUILD)/railjoiner: app/main.scm app/ui.html $(OBJS) $(BUILD)/webview_impl.o $(BUILD)/dialogs.o
	cd $(BUILD) && csc -static -O2 -d1 ../app/main.scm webview_impl.o dialogs.o -o railjoiner \
	  -C "$(UI_CFLAGS) -DWEBVIEW_STATIC -w" -L "$(UI_LIBS)"

# The window's self-tests, on a virtual display (needs xvfb-run).
selftest: app
	tools/selftest

# The Debian package, build/railjoiner_VERSION_ARCH.deb (needs dpkg-dev).
deb: app
	tools/make-deb
endif

tools: $(OBJS) $(RES_DEP)
	cd $(BUILD) && csc -static -O1 -d1 ../tools/rj-import.scm $(RES) -o rj-import$(EXE)

# The manual as web pages, in build/manual, for the web server.
manual: $(OBJS) $(RES_DEP)
	cd $(BUILD) && csc -static -O1 -d1 ../tools/rj-manual.scm $(RES) -o rj-manual$(EXE)
	rm -rf $(BUILD)/manual
	$(BUILD)/rj-manual$(EXE) $(BUILD)/manual

# Imports the real files outside the repository, XTrackCAD's own examples among
# them where it is installed. Skips any that are missing. Six run at once, each
# with a share of the files and a count of its own at the end.
EXAMPLES := /usr/share/xtrkcad/examples
corpus: $(OBJS) $(RES_DEP)
	cd $(BUILD) && csc -static -O1 -d1 ../tests/corpus.scm $(RES) -o run-corpus$(EXE)
	cd $(BUILD) && seq 6 | xargs -P 6 -I K ./run-corpus$(EXE) --part K 6 ../../free-mon ../../Misfits $(EXAMPLES)

clean:
	rm -rf $(BUILD)

.PHONY: all libs test app tools manual corpus clean selftest deb
