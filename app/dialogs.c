/* dialogs.c - the system file dialogs, the window's close button, and what
 * happens when the page's process ends, for Linux through GTK 4. Windows' are in dialogs_win.cc; macOS will need its own.
 *
 * The file dialog is asynchronous: rj_file_dialog opens it and returns at once,
 * and the answer goes back to the page as the reply to call id, as a JSON
 * string holding the chosen path, or null if the dialog was cancelled.
 */

#include <gtk/gtk.h>
#include <webview/webview.h>
#include <string.h>

struct pick {
  webview_t w;
  char *id;
  int save;                     /* 0 open, 1 save, 2 a folder */
};

/* path as a JSON string. */
static char *json_string(const char *path) {
  GString *s = g_string_new("\"");
  for (const char *c = path; *c; c++) {
    if (*c == '"' || *c == '\\') g_string_append_c(s, '\\'), g_string_append_c(s, *c);
    else if ((unsigned char)*c < 0x20) g_string_append_printf(s, "\\u%04x", *c);
    else g_string_append_c(s, *c);
  }
  g_string_append_c(s, '"');
  return g_string_free(s, FALSE);
}

static void answered(GObject *source, GAsyncResult *result, gpointer data) {
  struct pick *p = data;
  GError *error = NULL;
  GFile *file = p->save == 2
    ? gtk_file_dialog_select_folder_finish(GTK_FILE_DIALOG(source), result, &error)
    : p->save
    ? gtk_file_dialog_save_finish(GTK_FILE_DIALOG(source), result, &error)
    : gtk_file_dialog_open_finish(GTK_FILE_DIALOG(source), result, &error);
  char *path = file ? g_file_get_path(file) : NULL;
  char *reply = path ? json_string(path) : g_strdup("null");
  webview_return(p->w, p->id, 0, reply);
  g_free(reply);
  g_free(path);
  if (file) g_object_unref(file);
  if (error) g_error_free(error);
  g_object_unref(source);
  g_free(p->id);
  g_free(p);
}

static void add_filter(GListStore *list, const char *name, const char **suffixes) {
  GtkFileFilter *f = gtk_file_filter_new();
  gtk_file_filter_set_name(f, name);
  for (; *suffixes; suffixes++) gtk_file_filter_add_suffix(f, *suffixes);
  g_list_store_append(list, f);
  g_object_unref(f);
}

/* Opens the dialog for call id. mode is 0 to open, 1, 2 or 3 for Save As of a
 * module, layout or venue, 4 to choose a layout's venue, 5 to name a PDF
 * a layout is printed to, 6 an XTrackCAD file, 7 an XTrackCAD module
 * (.xti), 8 a DXF file to export to, 9 the parts file a part is saved
 * into, 10 a folder, for the settings, and 11 a PNG picture to export to. folder is where it
 * starts, and name the file name it suggests when saving; either may be "". */
void rj_file_dialog(webview_t w, const char *id, int mode,
                    const char *folder, const char *name) {
  static const char *openable[] = {"rjm", "rjl", "rjv", "rjp", "xtc", "xti", NULL};
  static const char *native[] = {"rjm", "rjl", "rjv", "rjp", NULL};
  static const char *parts[] = {"rjp", NULL};
  static const char *xtrkcad[] = {"xtc", "xti", NULL};
  static const char *module[] = {"rjm", NULL};
  static const char *layout[] = {"rjl", NULL};
  static const char *venue[] = {"rjv", NULL};
  static const char *pdf[] = {"pdf", NULL};
  static const char *xtc[] = {"xtc", NULL};
  static const char *xti[] = {"xti", NULL};
  static const char *dxf[] = {"dxf", NULL};
  static const char *png[] = {"png", NULL};
  static const char *titles[] = {"Open", "Save module as", "Save layout as",
                                 "Save venue as", "Choose the venue", "Print to PDF",
                                 "Export to XTrackCAD", "Export a module for XTrackCAD",
                                 "Export to DXF", "Save the part into", "Choose a folder",
                                 "Export a picture"};
  int save = (mode >= 1 && mode <= 3) || (mode >= 5 && mode <= 9) || mode == 11;

  GtkFileDialog *d = gtk_file_dialog_new();
  gtk_file_dialog_set_title(d, titles[mode >= 0 && mode <= 11 ? mode : 0]);
  gtk_file_dialog_set_modal(d, TRUE);
  if (folder && *folder) {
    GFile *f = g_file_new_for_path(folder);
    gtk_file_dialog_set_initial_folder(d, f);
    g_object_unref(f);
  }
  if (mode == 10) {
    struct pick *p = g_new0(struct pick, 1);
    p->w = w;
    p->id = g_strdup(id);
    p->save = 2;
    gtk_file_dialog_select_folder(d, GTK_WINDOW(webview_get_window(w)), NULL, answered, p);
    return;
  }
  GListStore *filters = g_list_store_new(GTK_TYPE_FILE_FILTER);
  if (save) {
    if (mode == 2) add_filter(filters, "Railjoiner layouts", layout);
    else if (mode == 3) add_filter(filters, "Railjoiner venues", venue);
    else if (mode == 5) add_filter(filters, "PDF files", pdf);
    else if (mode == 6) add_filter(filters, "XTrackCAD files", xtc);
    else if (mode == 7) add_filter(filters, "XTrackCAD modules", xti);
    else if (mode == 8) add_filter(filters, "DXF files", dxf);
    else if (mode == 9) add_filter(filters, "Railjoiner parts files", parts);
    else if (mode == 11) add_filter(filters, "PNG pictures", png);
    else add_filter(filters, "Railjoiner modules", module);
    if (name && *name) gtk_file_dialog_set_initial_name(d, name);
  } else if (mode == 4) {
    add_filter(filters, "Railjoiner venues", venue);
  } else {
    add_filter(filters, "Modules, layouts, venues, parts and XTrackCAD files", openable);
    add_filter(filters, "Railjoiner files", native);
    add_filter(filters, "XTrackCAD files", xtrkcad);
  }
  gtk_file_dialog_set_filters(d, G_LIST_MODEL(filters));
  g_object_unref(filters);

  struct pick *p = g_new0(struct pick, 1);
  p->w = w;
  p->id = g_strdup(id);
  p->save = save;
  GtkWindow *parent = GTK_WINDOW(webview_get_window(w));
  if (save) gtk_file_dialog_save(d, parent, NULL, answered, p);
  else gtk_file_dialog_open(d, parent, NULL, answered, p);
}

struct opened {
  webview_t w;
  char *id;
};

static void launched(GObject *source, GAsyncResult *result, gpointer data) {
  struct opened *p = data;
  gboolean ok = gtk_uri_launcher_launch_finish(GTK_URI_LAUNCHER(source), result, NULL);
  webview_return(p->w, p->id, 0, ok ? "true" : "false");
  g_free(p->id);
  g_free(p);
}

/* Opens a web address in the person's browser, and answers call id with
 * whether it could. */
void rj_open_address(webview_t w, const char *id, const char *address) {
  struct opened *p = g_new0(struct opened, 1);
  p->w = w;
  p->id = g_strdup(id);
  GtkUriLauncher *l = gtk_uri_launcher_new(address);
  gtk_uri_launcher_launch(l, GTK_WINDOW(webview_get_window(w)), NULL, launched, p);
  g_object_unref(l);
}

/* The close button asks the page, as Ctrl-Q does: it quits at once if nothing
 * is unsaved, and otherwise asks first. The window stays until the page says. */
static gboolean page_gone = FALSE;

/* In main.scm: loads the page again, or gives up. */
extern void rj_page_ended(int fatal);

static gboolean close_requested(GtkWindow *window, gpointer data) {
  (void)window;
  if (page_gone) return FALSE;  /* nothing left to ask */
  webview_eval((webview_t)data, "quit()");
  return TRUE;
}

static void tell_ended(webview_t w, void *arg) {
  (void)w; (void)arg;
  rj_page_ended(0);
}

/* The page's own process has ended, by a crash say. What is open is held by
 * this one, so the page is loaded again, once this signal is done with. */
static void page_ended(gpointer view, int reason, gpointer data) {
  (void)view; (void)reason;
  webview_dispatch((webview_t)data, tell_ended, NULL);
}

static void said(GObject *source, GAsyncResult *result, gpointer data) {
  gtk_alert_dialog_choose_finish(GTK_ALERT_DIALOG(source), result, NULL);
  webview_terminate((webview_t)data);
}

/* The page is gone for good: says so, and closes the window once that is
 * read. The close button works meanwhile. */
void rj_farewell(webview_t w, const char *title, const char *text) {
  page_gone = TRUE;
  GtkAlertDialog *d = gtk_alert_dialog_new("%s", title);
  const char *buttons[] = {"Close Railjoiner", NULL};
  gtk_alert_dialog_set_detail(d, text);
  gtk_alert_dialog_set_buttons(d, buttons);
  gtk_alert_dialog_choose(d, GTK_WINDOW(webview_get_window(w)), NULL, said, w);
  g_object_unref(d);
}

void rj_catch_close(webview_t w) {
  g_signal_connect(webview_get_window(w), "close-request",
                   G_CALLBACK(close_requested), w);
  g_signal_connect(webview_get_native_handle(w, WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER),
                   "web-process-terminated", G_CALLBACK(page_ended), w);
}

/* Ends the page's process, as a crash would, for testing. */
extern void webkit_web_view_terminate_web_process(void *view);
void rj_crash_page(webview_t w) {
  webkit_web_view_terminate_web_process(
      webview_get_native_handle(w, WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER));
}

/* Presses the close button, for testing. */
void rj_press_close(webview_t w) {
  gtk_window_close(GTK_WINDOW(webview_get_window(w)));
}

/* Before the window is made: the name window managers know it by (WM_CLASS, or
 * Wayland's app id), to give it the place and size the person has asked for,
 * and its icon. As railjoiner.desktop's StartupWMClass. */
void rj_name_program(void) {
  g_set_prgname("railjoiner");
  g_set_application_name("Railjoiner");
}

/* Windows' borrows its parent's console for --version; here output always
   has somewhere to go. */
void rj_attach_console(void) {}

/* The person's Documents folder, from XDG's user-dirs, or NULL. */
const char *rj_documents_folder(void) {
  return g_get_user_special_dir(G_USER_DIRECTORY_DOCUMENTS);
}
