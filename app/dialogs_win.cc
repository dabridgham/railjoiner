/* dialogs_win.cc - the system file dialogs, the window's close button, and
 * what happens when the page's process ends, for Windows. The same functions as dialogs.c (GTK), with the same modes,
 * titles and filters, and the same answers to the page.
 *
 * The file dialog is asynchronous to the page: rj_file_dialog asks for it to
 * be opened once the current call has returned, and the answer goes back as
 * the reply to call id, as a JSON string holding the chosen path, or null if
 * the dialog was cancelled. The dialog itself is modal to the window.
 */

#define WEBVIEW_HEADER
#define WEBVIEW_STATIC
#include <webview/webview.h>

#include <windows.h>
#include <WebView2.h>
#include <commctrl.h>
#include <shobjidl.h>
#include <shlobj.h>
#include <knownfolders.h>

#include <string>
#include <vector>

/* In main.scm: loads the page again, or gives up. */
extern "C" void rj_page_ended(int fatal);

namespace {

std::wstring widen(const char *s) {
  if (!s || !*s) return std::wstring();
  int n = MultiByteToWideChar(CP_UTF8, 0, s, -1, nullptr, 0);
  if (n <= 0) return std::wstring();
  std::wstring out(n, L'\0');
  MultiByteToWideChar(CP_UTF8, 0, s, -1, &out[0], n);
  out.resize(n - 1);
  return out;
}

std::string narrow(const wchar_t *s) {
  if (!s || !*s) return std::string();
  int n = WideCharToMultiByte(CP_UTF8, 0, s, -1, nullptr, 0, nullptr, nullptr);
  if (n <= 0) return std::string();
  std::string out(n, '\0');
  WideCharToMultiByte(CP_UTF8, 0, s, -1, &out[0], n, nullptr, nullptr);
  out.resize(n - 1);
  return out;
}

/* path as a JSON string. */
std::string json_string(const std::string &path) {
  std::string s = "\"";
  for (unsigned char c : path) {
    if (c == '"' || c == '\\') {
      s += '\\';
      s += (char)c;
    } else if (c < 0x20) {
      char buf[8];
      wsprintfA(buf, "\\u%04x", c);
      s += buf;
    } else {
      s += (char)c;
    }
  }
  return s + "\"";
}

struct filter {
  const wchar_t *name;
  const wchar_t *spec;
};

struct pick {
  webview_t w;
  std::string id;
  int mode;
  std::wstring folder, name;
};

/* The dialog for p, run on the window's thread once the call that asked for
 * it has returned. COM is already initialised there, by webview. */
void open_dialog(webview_t, void *arg) {
  pick *p = static_cast<pick *>(arg);
  static const wchar_t *titles[] = {
      L"Open", L"Save module as", L"Save layout as", L"Save venue as",
      L"Choose the venue", L"Print to PDF", L"Export to XTrackCAD",
      L"Export a module for XTrackCAD", L"Export to DXF", L"Save the part into",
      L"Choose a folder", L"Export a picture"};
  int mode = p->mode;
  bool save = (mode >= 1 && mode <= 3) || (mode >= 5 && mode <= 9) || mode == 11;

  std::vector<filter> filters;
  const wchar_t *ext = nullptr; /* the default extension when saving */
  if (save) {
    switch (mode) {
    case 2: filters.push_back({L"Railjoiner layouts", L"*.rjl"}); ext = L"rjl"; break;
    case 3: filters.push_back({L"Railjoiner venues", L"*.rjv"}); ext = L"rjv"; break;
    case 5: filters.push_back({L"PDF files", L"*.pdf"}); ext = L"pdf"; break;
    case 6: filters.push_back({L"XTrackCAD files", L"*.xtc"}); ext = L"xtc"; break;
    case 7: filters.push_back({L"XTrackCAD modules", L"*.xti"}); ext = L"xti"; break;
    case 8: filters.push_back({L"DXF files", L"*.dxf"}); ext = L"dxf"; break;
    case 9: filters.push_back({L"Railjoiner parts files", L"*.rjp"}); ext = L"rjp"; break;
    case 11: filters.push_back({L"PNG pictures", L"*.png"}); ext = L"png"; break;
    default: filters.push_back({L"Railjoiner modules", L"*.rjm"}); ext = L"rjm"; break;
    }
  } else if (mode == 4) {
    filters.push_back({L"Railjoiner venues", L"*.rjv"});
  } else if (mode != 10) {
    filters.push_back({L"Modules, layouts, venues, parts and XTrackCAD files",
                       L"*.rjm;*.rjl;*.rjv;*.rjp;*.xtc;*.xti"});
    filters.push_back({L"Railjoiner files", L"*.rjm;*.rjl;*.rjv;*.rjp"});
    filters.push_back({L"XTrackCAD files", L"*.xtc;*.xti"});
  }

  std::string reply = "null";
  IFileDialog *d = nullptr;
  HRESULT hr = CoCreateInstance(save ? CLSID_FileSaveDialog : CLSID_FileOpenDialog,
                                nullptr, CLSCTX_INPROC_SERVER,
                                save ? IID_IFileSaveDialog : IID_IFileOpenDialog,
                                reinterpret_cast<void **>(&d));
  if (SUCCEEDED(hr)) {
    d->SetTitle(titles[mode >= 0 && mode <= 11 ? mode : 0]);
    FILEOPENDIALOGOPTIONS opts = 0;
    d->GetOptions(&opts);
    opts |= FOS_FORCEFILESYSTEM | FOS_NOCHANGEDIR;
    if (mode == 10) opts |= FOS_PICKFOLDERS;
    // A part joins those already in its file, so nothing is replaced.
    else if (save && mode == 9) opts &= ~FOS_OVERWRITEPROMPT;
    else if (save) opts |= FOS_OVERWRITEPROMPT;
    else opts |= FOS_FILEMUSTEXIST;
    d->SetOptions(opts);
    if (!filters.empty()) {
      std::vector<COMDLG_FILTERSPEC> specs;
      for (auto &f : filters) specs.push_back({f.name, f.spec});
      d->SetFileTypes((UINT)specs.size(), specs.data());
      d->SetFileTypeIndex(1);
    }
    if (ext) d->SetDefaultExtension(ext);
    if (!p->folder.empty()) {
      IShellItem *f = nullptr;
      if (SUCCEEDED(SHCreateItemFromParsingName(p->folder.c_str(), nullptr,
                                                IID_IShellItem,
                                                reinterpret_cast<void **>(&f)))) {
        d->SetFolder(f);
        f->Release();
      }
    }
    if (save && !p->name.empty()) d->SetFileName(p->name.c_str());

    HWND parent = static_cast<HWND>(webview_get_window(p->w));
    if (SUCCEEDED(d->Show(parent))) {
      IShellItem *item = nullptr;
      if (SUCCEEDED(d->GetResult(&item))) {
        PWSTR path = nullptr;
        if (SUCCEEDED(item->GetDisplayName(SIGDN_FILESYSPATH, &path))) {
          reply = json_string(narrow(path));
          CoTaskMemFree(path);
        }
        item->Release();
      }
    }
    d->Release();
  }
  webview_return(p->w, p->id.c_str(), 0, reply.c_str());
  delete p;
}

/* The close button asks the page, as Ctrl-Q does: it quits at once if nothing
 * is unsaved, and otherwise asks first. The window stays until the page says. */
bool page_gone = false;

LRESULT CALLBACK close_requested(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp,
                                 UINT_PTR, DWORD_PTR data) {
  if (msg == WM_CLOSE && !page_gone) { /* gone, there is nothing left to ask */
    webview_eval(reinterpret_cast<webview_t>(data), "quit()");
    return 0;
  }
  return DefSubclassProc(hwnd, msg, wp, lp);
}

void tell_ended(webview_t, void *fatal) { rj_page_ended(fatal ? 1 : 0); }

ICoreWebView2 *core_webview(webview_t w) {
  auto controller = static_cast<ICoreWebView2Controller *>(
      webview_get_native_handle(w, WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER));
  ICoreWebView2 *core = nullptr;
  if (controller) controller->get_CoreWebView2(&core);
  return core; /* the caller releases it */
}

/* A process of WebView2's has ended. What is open is held by this program, so
 * after the page's own (the renderer) the page is loaded again, once this
 * event is done with. After the browser's there is nothing to load it in. The
 * others (drawing, say) WebView2 starts again by itself, and a page slow to
 * answer, as in a long solve, is left to finish. */
class process_watcher : public ICoreWebView2ProcessFailedEventHandler {
public:
  explicit process_watcher(webview_t w) : m_w(w) {}
  virtual ~process_watcher() = default;
  ULONG STDMETHODCALLTYPE AddRef() override { return InterlockedIncrement(&m_refs); }
  ULONG STDMETHODCALLTYPE Release() override {
    LONG n = InterlockedDecrement(&m_refs);
    if (n == 0) delete this;
    return n;
  }
  HRESULT STDMETHODCALLTYPE QueryInterface(REFIID riid, void **ppv) override {
    if (!ppv) return E_POINTER;
    if (IsEqualIID(riid, IID_IUnknown) || IsEqualIID(riid, IID_ICoreWebView2ProcessFailedEventHandler)) {
      *ppv = static_cast<ICoreWebView2ProcessFailedEventHandler *>(this);
      AddRef();
      return S_OK;
    }
    *ppv = nullptr;
    return E_NOINTERFACE;
  }
  HRESULT STDMETHODCALLTYPE Invoke(ICoreWebView2 *,
                                   ICoreWebView2ProcessFailedEventArgs *args) override {
    COREWEBVIEW2_PROCESS_FAILED_KIND kind;
    if (FAILED(args->get_ProcessFailedKind(&kind))) return S_OK;
    if (kind == COREWEBVIEW2_PROCESS_FAILED_KIND_BROWSER_PROCESS_EXITED)
      webview_dispatch(m_w, tell_ended, this); /* anything but null: fatal */
    else if (kind == COREWEBVIEW2_PROCESS_FAILED_KIND_RENDER_PROCESS_EXITED)
      webview_dispatch(m_w, tell_ended, nullptr);
    return S_OK;
  }

private:
  webview_t m_w;
  LONG m_refs = 1;
};

} // namespace

/* Opens the dialog for call id. mode is 0 to open, 1, 2 or 3 for Save As of a
 * module, layout or venue, 4 to choose a layout's venue, 5 to name a PDF
 * a layout is printed to, 6 an XTrackCAD file, 7 an XTrackCAD module
 * (.xti), 8 a DXF file to export to, 9 the parts file a part is saved
 * into, 10 a folder, for the settings, and 11 a PNG picture to export to.
 * folder is where it starts, and name the file name it suggests when saving;
 * either may be "". */
extern "C" void rj_file_dialog(webview_t w, const char *id, int mode,
                               const char *folder, const char *name) {
  pick *p = new pick{w, id ? id : "", mode, widen(folder), widen(name)};
  for (auto &c : p->folder) /* the shell parses only Windows separators */
    if (c == L'/') c = L'\\';
  webview_dispatch(w, open_dialog, p);
}

struct address {
  webview_t w;
  std::string id;
  std::wstring url;
};

/* Once the call that asked has returned, as the dialog is: starting a browser
 * may run messages, which must not call back into a call still going. */
static void open_address(webview_t, void *arg) {
  address *p = static_cast<address *>(arg);
  HINSTANCE r = ShellExecuteW(static_cast<HWND>(webview_get_window(p->w)), L"open",
                              p->url.c_str(), nullptr, nullptr, SW_SHOWNORMAL);
  webview_return(p->w, p->id.c_str(), 0, reinterpret_cast<INT_PTR>(r) > 32 ? "true" : "false");
  delete p;
}

/* Opens a web address in the person's browser, and answers call id with
 * whether it could. */
extern "C" void rj_open_address(webview_t w, const char *id, const char *url) {
  webview_dispatch(w, open_address, new address{w, id ? id : "", widen(url)});
}

extern "C" void rj_catch_close(webview_t w) {
  SetWindowSubclass(static_cast<HWND>(webview_get_window(w)), close_requested, 1,
                    reinterpret_cast<DWORD_PTR>(w));
  if (ICoreWebView2 *core = core_webview(w)) {
    EventRegistrationToken token;
    process_watcher *watcher = new process_watcher(w);
    core->add_ProcessFailed(watcher, &token);
    watcher->Release();
    core->Release();
  }
}

/* The page is gone for good: says so, and closes the window once that is
 * read. */
extern "C" void rj_farewell(webview_t w, const char *title, const char *text) {
  page_gone = true;
  MessageBoxW(static_cast<HWND>(webview_get_window(w)), widen(text).c_str(),
              widen(title).c_str(), MB_OK | MB_ICONWARNING);
  webview_terminate(w);
}

/* Ends the page's process, as a crash would, for testing. */
extern "C" void rj_crash_page(webview_t w) {
  if (ICoreWebView2 *core = core_webview(w)) {
    core->CallDevToolsProtocolMethod(L"Page.crash", L"{}", nullptr);
    core->Release();
  }
}

/* Presses the close button, for testing. */
extern "C" void rj_press_close(webview_t w) {
  PostMessageW(static_cast<HWND>(webview_get_window(w)), WM_CLOSE, 0, 0);
}

/* The person's Documents folder, wherever it is redirected (OneDrive), in
   UTF-8, or NULL. */
extern "C" const char *rj_documents_folder(void) {
  static std::string folder;
  PWSTR w = nullptr;
  if (FAILED(SHGetKnownFolderPath(FOLDERID_Documents, 0, nullptr, &w))) {
    CoTaskMemFree(w);
    return nullptr;
  }
  folder = narrow(w);
  CoTaskMemFree(w);
  return folder.empty() ? nullptr : folder.c_str();
}

/* For Linux's window managers; Windows knows a program by its file. */
extern "C" void rj_name_program(void) {}

/* So --version prints in the console it was typed in. A windowed program
   has no console; when its output goes nowhere, it borrows the parent's.
   Output piped or sent to a file already has somewhere to go, and keeps it. */
extern "C" void rj_attach_console(void) {
  HANDLE h = GetStdHandle(STD_OUTPUT_HANDLE);
  if ((h == NULL || h == INVALID_HANDLE_VALUE) && AttachConsole(ATTACH_PARENT_PROCESS)) {
    freopen("CONOUT$", "w", stdout);
    freopen("CONOUT$", "w", stderr);
  }
}
