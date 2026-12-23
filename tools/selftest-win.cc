// selftest-win.cc - Windows only: runs a program on a desktop of its own, so a
// window it opens is never on the person's screen and cannot take their
// keyboard or be typed into. tools/selftest-win uses it for the window's
// self-tests, as tools/selftest uses xvfb-run on Linux.
//
//   selftest-win SECONDS PROGRAM [ARGS...]
//
// The program's output goes to this one's. Exits with the program's status,
// or 124 if it is still running after SECONDS, when it is stopped.

#include <windows.h>

#include <cstdio>
#include <cwchar>
#include <string>

static std::wstring quoted(const wchar_t *arg) {
  std::wstring a(arg);
  if (!a.empty() && a.find_first_of(L" \t\"") == std::wstring::npos) return a;
  std::wstring out = L"\"";
  size_t slashes = 0;
  for (wchar_t c : a) {
    if (c == L'\\') { slashes++; continue; }
    if (c == L'"') out.append(slashes * 2 + 1, L'\\');
    else out.append(slashes, L'\\');
    slashes = 0;
    out += c;
  }
  out.append(slashes * 2, L'\\');
  return out + L"\"";
}

int wmain(int argc, wchar_t **argv) {
  if (argc < 3) {
    std::fwprintf(stderr, L"usage: selftest-win SECONDS PROGRAM [ARGS...]\n");
    return 2;
  }
  DWORD seconds = (DWORD)_wtoi(argv[1]);
  std::wstring cmd;
  for (int i = 2; i < argc; i++) {
    if (i > 2) cmd += L' ';
    cmd += quoted(argv[i]);
  }

  // A desktop of this process's own, named for it so that runs at the same
  // time do not share one. It goes when the last handle to it closes.
  wchar_t name[64];
  swprintf(name, 64, L"railjoiner-selftest-%lu", GetCurrentProcessId());
  HDESK desk = CreateDesktopW(name, nullptr, nullptr, 0, GENERIC_ALL, nullptr);
  if (!desk) {
    std::fwprintf(stderr, L"selftest-win: cannot make a desktop (%lu)\n", GetLastError());
    return 2;
  }

  STARTUPINFOW si{};
  si.cb = sizeof si;
  si.lpDesktop = name;
  si.dwFlags = STARTF_USESTDHANDLES;
  si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
  si.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
  si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
  // In a job, so that WebView2's browser processes, which the program
  // starts, go with it when it is stopped, or when this one ends.
  HANDLE job = CreateJobObjectW(nullptr, nullptr);
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits{};
  limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  SetInformationJobObject(job, JobObjectExtendedLimitInformation, &limits, sizeof limits);

  PROCESS_INFORMATION pi{};
  if (!CreateProcessW(nullptr, &cmd[0], nullptr, nullptr, TRUE, CREATE_SUSPENDED,
                      nullptr, nullptr, &si, &pi)) {
    std::fwprintf(stderr, L"selftest-win: cannot start %ls (%lu)\n", argv[2], GetLastError());
    CloseHandle(job);
    CloseDesktop(desk);
    return 2;
  }
  AssignProcessToJobObject(job, pi.hProcess);
  ResumeThread(pi.hThread);

  DWORD status = 124;
  if (WaitForSingleObject(pi.hProcess, seconds * 1000) == WAIT_TIMEOUT) {
    std::fwprintf(stderr, L"selftest-win: stopped after %lu seconds\n", seconds);
    TerminateJobObject(job, 124);
    WaitForSingleObject(pi.hProcess, 5000);
  } else {
    GetExitCodeProcess(pi.hProcess, &status);
    // The shell keeps only the low byte, which hides a crash's NTSTATUS.
    if (status != 0)
      std::fwprintf(stderr, L"selftest-win: %ls ended with status 0x%08lX\n", argv[2], status);
  }
  CloseHandle(pi.hThread);
  CloseHandle(pi.hProcess);
  CloseHandle(job); // ends whatever of the job is left
  CloseDesktop(desk);
  return (int)status;
}
