# Needs: chicken-bin, libchicken-dev, g++, libgtk-4-dev, libwebkitgtk-6.0-dev.
# Without the -dev package, point WK_ROOT at an unpacked copy of its .debs.
WEBVIEW := ../../third_party/webview/core/include
WK_ROOT ?=
LIBDIR  := /usr/lib/x86_64-linux-gnu
GTK_CFLAGS := $(shell pkg-config --cflags gtk4 glib-2.0)
WK_CFLAGS  := -I$(WK_ROOT)/usr/include/webkitgtk-6.0 -I$(WK_ROOT)/usr/include/libsoup-3.0
LIBS := $(LIBDIR)/libwebkitgtk-6.0.so.4 $(LIBDIR)/libjavascriptcoregtk-6.0.so.1 \
        $(LIBDIR)/libsoup-3.0.so.0 $(shell pkg-config --libs gtk4 glib-2.0) -ldl -lstdc++

spike: app.scm cornu.scm xtc.scm pdf.scm webview_impl.o
	csc -O3 -d1 app.scm webview_impl.o -o spike \
	  -C "-I$(WEBVIEW) $(GTK_CFLAGS) $(WK_CFLAGS) -DWEBVIEW_STATIC -w" \
	  -L "$(LIBS)"

webview_impl.o: webview_impl.cc
	g++ -std=c++14 -O2 -c $< -o $@ -I$(WEBVIEW) $(GTK_CFLAGS) $(WK_CFLAGS) \
	  -DWEBVIEW_STATIC -DWEBVIEW_GTK

clean:
	rm -f spike *.o app.c

.PHONY: clean
