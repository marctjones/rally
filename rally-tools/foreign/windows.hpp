#define NOMINMAX
#define UNICODE
#define _UNICODE
#define WINVER 0x0A00
#define _WIN32_WINNT 0x0A00
#define NTDDI_VERSION 0x0A000007
#define CINTERFACE       // the tables of COM's methods as structures
#include "check.hpp"
#include <windows.h>
#include <windowsx.h>
#include <cstdlib>
#include <dwmapi.h>
#include <imm.h>
#include <objidl.h>
#include <ole2.h>
#include <powrprof.h>
#include <prntvpt.h>
#include <psapi.h>
#include <shellapi.h>
#include <shellscalingapi.h>
#include <shlobj.h>
#include <shobjidl.h>
#include <spellcheck.h>
#include <wincred.h>
#include <winspool.h>
#include <xpsprint.h>
#include <commctrl.h>
#if __has_include(<icu.h>)
#include <icu.h>
#endif
// Documented (Microsoft's "StartDocDlg function") and in winspool.drv, and in no header of the kit's
extern "C" LPWSTR WINAPI StartDocDlgW(HANDLE, DOCINFOW *);
// Numbers that the headers give as pointers, which no compiler compares: here they are numbers
#undef MAKEINTRESOURCEW
#define MAKEINTRESOURCEW(n) (n)
#define HWND LONG_PTR
#define HKEY ULONG_PTR
#define HANDLE LONG_PTR
#define DPI_AWARENESS_CONTEXT LONG_PTR
