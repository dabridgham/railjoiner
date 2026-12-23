# The window on Windows, included by the Makefile when $(OS) is Windows_NT.
# Built in MSYS2's UCRT64 shell (make, gcc, unzip) with Chicken built there.
#
# webview's WebView2 (Edge) backend, with the system file dialog and close
# button from app/dialogs_win.cc. WebView2.h comes from Microsoft's WebView2
# SDK, under Microsoft's licence: fetched from nuget.org into build/webview2,
# checked against its hash and never committed. The version is the one
# webview 0.12.0 pins. webview's built-in loader is used, so there is no
# WebView2Loader.dll; the WebView2 runtime is part of Windows 11.
#
# Every program is linked with app/railjoiner.manifest, which makes the C
# runtime's file calls take UTF-8 paths (see the manifest).

WEBVIEW := ../third_party/webview/core/include
WEBVIEW_MINGW := ../third_party/webview/compatibility/mingw/include
WEBVIEW2_VERSION := 1.0.1150.38
# Its SHA-512 matched nuget.org's catalog entry when this was pinned.
WEBVIEW2_SHA256 := 921c004bd1764b585496b2eb3eec0a59a9a98e698246f1d9a3f1c08d1d84ebd5
WEBVIEW2_H := $(BUILD)/webview2/build/native/include/WebView2.h

UI_CFLAGS = -I$(WEBVIEW) -I$(WEBVIEW_MINGW) -Iwebview2/build/native/include
# A 32 MiB stack. Windows gives a program 1 MiB unless told, Linux 8, and
# Chicken allocates on the C stack: before the page's requests were copied
# onto the heap, a self-test's 2.4 MiB report overflowed 1 MiB. Kept as
# headroom.
#
# -mwindows makes it a windowed program: started from the Start menu or
# Explorer, a console program gets a console window beside its own. Its
# --version then borrows the console it was typed in (rj_attach_console).
UI_LIBS = -ladvapi32 -lole32 -lshell32 -lshlwapi -luser32 -lversion \
  -lcomctl32 -luuid -static-libgcc -Wl,-Bstatic -lstdc++ -lwinpthread -Wl,-Bdynamic \
  -Wl,--stack,33554432 -mwindows

app: $(BUILD)/railjoiner.exe

$(WEBVIEW2_H):
	@mkdir -p $(BUILD)/webview2
	curl -fsSL -o $(BUILD)/webview2/webview2.nupkg \
	  https://www.nuget.org/api/v2/package/Microsoft.Web.WebView2/$(WEBVIEW2_VERSION)
	echo "$(WEBVIEW2_SHA256)  $(BUILD)/webview2/webview2.nupkg" | sha256sum -c --quiet
	cd $(BUILD)/webview2 && unzip -q -o webview2.nupkg 'build/native/include/*'
	@touch $@

$(BUILD)/railjoiner-res.obj: app/railjoiner.rc app/railjoiner.manifest app/railjoiner.ico \
  $(BUILD)/rj-version.h
	@mkdir -p $(BUILD)
	windres -I app -I $(BUILD) app/railjoiner.rc -O coff -o $@

# The version for the resource: "0.1.0", and 0,1,0,0 as Windows counts it.
$(BUILD)/rj-version.h: VERSION
	@mkdir -p $(BUILD)
	v=$$(tr -d ' \r\n' < VERSION); n=$$(echo "$$v" | tr . ,); \
	  case "$$n" in *,*,*,*) ;; *,*,*) n="$$n,0" ;; *,*) n="$$n,0,0" ;; *) n="$$n,0,0,0" ;; esac; \
	  printf '#define RJ_VERSION "%s"\n#define RJ_VERSION_NUM %s\n' "$$v" "$$n" > $@

$(BUILD)/webview_impl.obj: app/webview_impl.cc $(WEBVIEW2_H)
	cd $(BUILD) && g++ -std=c++14 -O2 -c ../app/webview_impl.cc -o webview_impl.obj \
	  $(UI_CFLAGS) -DWEBVIEW_STATIC -DWEBVIEW_EDGE

$(BUILD)/dialogs_win.obj: app/dialogs_win.cc $(WEBVIEW2_H)
	cd $(BUILD) && g++ -std=c++14 -O2 -c ../app/dialogs_win.cc -o dialogs_win.obj \
	  $(UI_CFLAGS)

$(BUILD)/railjoiner.exe: app/main.scm app/ui.html $(OBJS) $(BUILD)/webview_impl.obj \
  $(BUILD)/dialogs_win.obj $(BUILD)/railjoiner-res.obj
	cd $(BUILD) && csc -static -O2 -d1 ../app/main.scm webview_impl.obj dialogs_win.obj railjoiner-res.obj \
	  -o railjoiner.exe -C "-I$(WEBVIEW) -DWEBVIEW_STATIC -w" -L "$(UI_LIBS)"

# Runs a program on a desktop of its own, for the self-tests.
$(BUILD)/selftest-win.exe: tools/selftest-win.cc
	@mkdir -p $(BUILD)
	g++ -std=c++14 -O2 -municode tools/selftest-win.cc -o $@ -static

# The window's self-tests, each on a desktop of its own.
selftest: app $(BUILD)/selftest-win.exe
	tools/selftest-win

# Opening, saving and listing files under a folder whose name is not ASCII,
# with the manifest and, to show what it is for, without.
utf8check: $(OBJS) $(BUILD)/railjoiner-res.obj
	cd $(BUILD) && csc -static -O1 -d1 ../tools/utf8-check.scm -o utf8-check-plain.exe
	cd $(BUILD) && csc -static -O1 -d1 ../tools/utf8-check.scm railjoiner-res.obj -o utf8-check.exe
	-tools/utf8-check build/utf8-check-plain.exe
	tools/utf8-check build/utf8-check.exe

# The installer, build/railjoiner-VERSION-setup.exe, made by Inno Setup 6.3
# or later (packaging/windows/railjoiner.iss). ISCC is where its compiler
# is: give ISCC=... if it was installed elsewhere, such as winget's
# AppData\Local\Programs. Its options take -, as / would be taken by MSYS2
# for a path.
ISCC ?= /c/Program Files (x86)/Inno Setup 6/ISCC.exe
installer: app
	"$(ISCC)" -Q -DAppVersion=$$(tr -d ' \r\n' < VERSION) packaging/windows/railjoiner.iss

.PHONY: utf8check installer
