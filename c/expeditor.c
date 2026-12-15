/* expeditor.c
 * Copyright 1984-2017 Cisco Systems, Inc.
 * 
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 * 
 * http://www.apache.org/licenses/LICENSE-2.0
 * 
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

#ifndef EXPEDITOR_EXTERNAL_USE
# include "system.h"
#endif

#ifdef FEATURE_EXPEDITOR

/* locally defined functions */
static IBOOL s_ee_init_term(iptr in, iptr out);
static ptr s_ee_read_char(IBOOL blockp);
static int s_ee_write_char_scalar(U32 scalar);
static int s_ee_char_width_scalar(U32 scalar);
static void s_ee_set_color(int color_id, IBOOL background);
static void s_ee_flush(void);
static ptr s_ee_get_screen_size(void);
static void s_ee_raw(void);
static void s_ee_noraw(void);
static void s_ee_enter_am_mode(void);
static IBOOL s_ee_delayed_wrap(void);
static void s_ee_exit_am_mode(void);
static void s_ee_pause(void);
static void s_ee_nanosleep(U32 secs, U32 nanosecs);
static ptr s_ee_get_clipboard(void);
static void s_ee_up(I32);
static void s_ee_down(I32);
static void s_ee_left(I32);
static void s_ee_right(I32);
static void s_ee_clear_eol(void);
static void s_ee_clear_eos(void);
static void s_ee_clear_screen(void);
static void s_ee_scroll_reverse(I32);
static void s_ee_bell(void);
static void s_ee_carriage_return(void);
static void s_ee_line_feed(void);

static INT init_status = -1;

#ifdef WIN32

#include <objbase.h>
#include <io.h>

static HANDLE hStdout, hStdin; 
static DWORD InMode, OutMode;

static IBOOL s_ee_init_term(iptr hIn, iptr hOut) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo;

  if (hIn == -1)
    hIn = (iptr)GetStdHandle(STD_INPUT_HANDLE);
  if (hOut == -1)
    hOut = (iptr)GetStdHandle(STD_OUTPUT_HANDLE);

  if (init_status != -1) {
    if ((HANDLE)hIn != hStdin)
      return 0;
    if ((HANDLE)hOut != hStdout)
      return 0;
    return init_status;
  }

  init_status =
    (hStdin = (HANDLE)hIn) != INVALID_HANDLE_VALUE
    && (hStdout = (HANDLE)hOut) != INVALID_HANDLE_VALUE
     && GetConsoleScreenBufferInfo(hStdout, &csbiInfo)
     && GetConsoleMode(hStdin, &InMode)
     && GetConsoleMode(hStdout, &OutMode);

  return init_status;
}

/* returns char, eof, #t (winched), or #f (nothing ready), the latter
   only if blockp is false */
static ptr s_ee_read_char(IBOOL blockp) {
  DWORD cNumRead;
  INPUT_RECORD irInBuf[1]; 
#ifdef PTHREADS
  ptr tc;
#endif /* PTHREADS */
  BOOL succ;
  /* Drain a repeated sequence of scalars with any replacements on either
     side before reading another console record. An unpaired high surrogate
     waits separately across nonblocking reads and resize notifications. */
  static U32 buf[20];
  static int bufidx = 0;
  static int buflen = 0;
  static int rptcnt = 0;
  static int replacements_before, replacements_after;
  static U32 high_surrogate;
  static int high_repeats;
  static IBOOL eof_pending;

  for (;;) {
    if (replacements_before != 0) {
      --replacements_before;
      return Schar(0xfffd);
    }
    if (buflen != 0) {
      int i = bufidx++;
      if (bufidx == buflen) {
        bufidx = 0;
        if (--rptcnt == 0) buflen = 0;
      }
      return Schar(buf[i]);
    }
    if (replacements_after != 0) {
      --replacements_after;
      return Schar(0xfffd);
    }
    if (eof_pending) {
      eof_pending = 0;
      return Seof_object;
    }

    if (!blockp) {
       DWORD NumberOfEvents;
       if (!GetNumberOfConsoleInputEvents(hStdin, &NumberOfEvents))
         S_error1("expeditor", "error getting console input: ~a",
                    S_LastErrorString());
       if (NumberOfEvents == 0) return Sfalse;
    }

#ifdef PTHREADS
    tc = get_thread_context();
    if (DISABLECOUNT(tc) == FIX(0)) {
        deactivate_thread(tc);
        succ = ReadConsoleInputW(hStdin, irInBuf, 1, &cNumRead);
        reactivate_thread(tc);
    } else {
        succ = ReadConsoleInputW(hStdin, irInBuf, 1, &cNumRead);
    }
#else /* PTHREADS */
    succ = ReadConsoleInputW(hStdin, irInBuf, 1, &cNumRead);
#endif /* PTHREADS */


    if (!succ)
      S_error1("expeditor", "error getting console info: ~a",
                 S_LastErrorString());
  
    if (cNumRead == 0) {
      if (high_repeats == 0) return Seof_object;
      replacements_before = high_repeats;
      high_repeats = 0;
      eof_pending = 1;
      continue;
    }
  
    switch(irInBuf[0].EventType) { 
      case KEY_EVENT: {
        KEY_EVENT_RECORD ker = irInBuf[0].Event.KeyEvent; 
        if (ker.bKeyDown && ker.wRepeatCount != 0) {
          U32 c = ker.uChar.UnicodeChar;
          rptcnt = ker.wRepeatCount;

          if (c >= 0xd800 && c < 0xdc00) {
            replacements_before = high_repeats;
            high_surrogate = c;
            high_repeats = rptcnt;
          } else if (c >= 0xdc00 && c < 0xe000) {
            buflen = 1;
            if (high_repeats == 0) {
              buf[0] = 0xfffd;
            } else {
              /* Match repeated high and low units, keeping excess units
                 on their original sides of the matched scalars. */
              if (rptcnt > high_repeats) {
                replacements_after = rptcnt - high_repeats;
                rptcnt = high_repeats;
              }
              high_repeats -= rptcnt;
              buf[0] = 0x10000 + ((high_surrogate - 0xd800) << 10) + (c - 0xdc00);
            }
          } else if (c != 0) {
            /* translate ^<space> to nul */
            if (c == 0x20 && (ker.dwControlKeyState & (LEFT_CTRL_PRESSED|RIGHT_CTRL_PRESSED)))
              buf[0] = 0;
            else
              buf[0] = c;
            buflen = 1;
          } else {
            switch (ker.wVirtualKeyCode) {
              case VK_DELETE:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = '3';
                buf[3] = '~';
                buflen = 4;
                break;
              case VK_NEXT: /* page-down */
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = '6';
                buf[3] = '~';
                buflen = 4;
                break;
              case VK_PRIOR: /* page-up */
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = '5';
                buf[3] = '~';
                buflen = 4;
                break;
              case VK_END:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'F';
                buflen = 3;
                break;
              case VK_HOME:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'H';
                buflen = 3;
                break;
              case VK_LEFT:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'D';
                buflen = 3;
                break;
              case VK_UP:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'A';
                buflen = 3;
                break;
              case VK_RIGHT:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'C';
                buflen = 3;
                break;
              case VK_DOWN:
                buf[0] = '\033';
                buf[1] = '[';
                buf[2] = 'B';
                buflen = 3;
                break;
             /* translate ^@ to nul */
              case 0x32:
                if (ker.dwControlKeyState & (LEFT_CTRL_PRESSED|RIGHT_CTRL_PRESSED)) {
                  buf[0] = 0;
                  buflen = 1;
                }
                break;
              default:
                break;
            }
          }
        }
        break;
      }
  
    /* this tells us when the buffer size changes, but nothing comes through
       when the window size changes. */
      case WINDOW_BUFFER_SIZE_EVENT: // scrn buf. resizing 
        return Strue;

    case MOUSE_EVENT: {
      MOUSE_EVENT_RECORD mer = irInBuf[0].Event.MouseEvent;
      short x = mer.dwMousePosition.X % 1000;
      short y = mer.dwMousePosition.Y % 1000;
      short bstate = mer.dwButtonState & 0xffff;
      short hbstate = mer.dwButtonState >> 16;
      static short obstate = 0;

      /* Mouse reporting starts with CSI [ < */
      bufidx = 0;
      buf[bufidx++] = '\033';
      buf[bufidx++] = '[';
      buf[bufidx++] = '<';

      /* button mask (+ extra information) */
      int bmask = 32;
      char action = 'm';

      if ((bstate & 1) ^ (obstate & 1)) {
	/* left button changed, keep bmask 0, remove possible movement flag */
	if (bstate & 1) {
	  action = 'M';
	}
	bmask = 0;
	obstate = (obstate & ~1) | (bstate & 1);
      } else if ((bstate & 2) ^ (obstate & 2)) {
	/* right button */
	if (bstate & 2) {
	  action = 'M';
	}
	bmask = 2;
	obstate = (obstate & ~2) | (bstate & 2);
      } else if ((bstate & 4) ^ (obstate & 4)) {
	/* middle (second left) button */
	if (bstate & 4) {
	  action = 'M';
	}
	bmask = 1;
	obstate = (obstate & ~4) | (bstate & 4);
      } else if (mer.dwEventFlags == 4) {
	/* MOUSE_WHEELED */
	action = 'M';
	if (hbstate > 0) {
	  /* positive: wheel down */
	  bmask = 65;
	} else {
	  /* negative: wheel up */
	  bmask = 64;
	}
      }
      if (bmask >= 10) {
	buf[bufidx++] = '0' + (bmask / 10);
      }
      buf[bufidx++] = '0' + (bmask % 10);
      buf[bufidx++] = ';';

      /* X coordinate */
      if (x >= 100) {
	buf[bufidx++] = '0' + (x / 100);
      }
      if (x >= 10) {
	buf[bufidx++] = '0' + ((x / 10) % 10);
      }
      buf[bufidx++] = '0' + (x % 10);
      buf[bufidx++] = ';';

      /* Y coordinate */
      if (y >= 100) {
	buf[bufidx++] = '0' + (y / 100);
      }
      if (y >= 10) {
	buf[bufidx++] = '0' + ((y / 10) % 10);
      }
      buf[bufidx++] = '0' + (y % 10);

      /* terminate with m/M based on button state changes */
      buf[bufidx++] = action;

      /* send however many characters were needed to encode the event */
      buflen = bufidx;
      bufidx = 0;
      rptcnt = 1;
      break;
    }
  
      default: 
        break; 
    }
    if (buflen != 0) {
      replacements_before = high_repeats;
      high_repeats = 0;
    }
  }
}

/* probably need write-char too */

static ptr s_ee_get_screen_size(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  return Scons(Sinteger(csbiInfo.srWindow.Bottom - csbiInfo.srWindow.Top + 1),
               Sinteger(csbiInfo.srWindow.Right - csbiInfo.srWindow.Left + 1));
}

static void s_ee_raw(void) {
 /* see http://msdn2.microsoft.com/en-us/library/ms686033.aspx */
  if (!SetConsoleMode(hStdin, ENABLE_WINDOW_INPUT)
        || !SetConsoleMode(hStdout, 0))
    S_error1("expeditor", "error setting console mode: ~a",
               S_LastErrorString());
}

static void s_ee_noraw(void) {
  if (!SetConsoleMode(hStdin, InMode) || !SetConsoleMode(hStdout, OutMode))
    S_error1("expeditor", "error setting console mode: ~a",
               S_LastErrorString());
}

static void s_ee_postoutput(void) { }
static void s_ee_nopostoutput(void) { }

static void s_ee_signal(void) {
  if (!SetConsoleMode(hStdin, ENABLE_WINDOW_INPUT | ENABLE_PROCESSED_INPUT))
    S_error1("expeditor", "error setting signal mode: ~a",
             S_LastErrorString());
}
      
static void s_ee_nosignal(void) {
  if (!SetConsoleMode(hStdin, ENABLE_WINDOW_INPUT))
    S_error1("expeditor", "error setting nosignal mode: ~a",
             S_LastErrorString());
}

static void s_ee_enter_am_mode(void) { return; }

static IBOOL s_ee_delayed_wrap(void) { return 0; }

static void s_ee_exit_am_mode(void) { return; }

static void s_ee_pause(void) { return; }

static void s_ee_nanosleep(U32 secs, U32 nanosecs) {
  Sleep((secs * 1000) + (nanosecs / 1000000));
}

static void s_ee_up(I32 n) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());
  
  cursor_pos.X = csbiInfo.dwCursorPosition.X;
  cursor_pos.Y = csbiInfo.dwCursorPosition.Y - n;

 /* ignore error, which can occur only if someone else screwed with screen */
  SetConsoleCursorPosition(hStdout, cursor_pos);
}

static void s_ee_down(I32 n) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());
  
  cursor_pos.X = csbiInfo.dwCursorPosition.X;
  cursor_pos.Y = csbiInfo.dwCursorPosition.Y + n;

 /* ignore error, which can occur only if someone else screwed with screen */
  SetConsoleCursorPosition(hStdout, cursor_pos);
}

static void s_ee_left(I32 n) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());
  
  cursor_pos.X = csbiInfo.dwCursorPosition.X - n;
  cursor_pos.Y = csbiInfo.dwCursorPosition.Y;

 /* ignore error, which can occur only if someone else screwed with screen */
  SetConsoleCursorPosition(hStdout, cursor_pos);
}

static void s_ee_right(I32 n) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  cursor_pos.X = csbiInfo.dwCursorPosition.X + n;
  cursor_pos.Y = csbiInfo.dwCursorPosition.Y;

 /* ignore error, which can occur only if someone else screwed with screen */
  SetConsoleCursorPosition(hStdout, cursor_pos);
}

static void s_ee_clear_eol(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  DWORD ntowrite, numwritten;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  ntowrite = csbiInfo.dwSize.X - csbiInfo.dwCursorPosition.X;

  if (!FillConsoleOutputCharacter(hStdout, (TCHAR)' ',
         ntowrite, csbiInfo.dwCursorPosition, &numwritten))
    S_error1("expeditor", "error clearing section of screen buffer: ~a",
               S_LastErrorString());

  if (!FillConsoleOutputAttribute(hStdout, csbiInfo.wAttributes,
         ntowrite, csbiInfo.dwCursorPosition, &numwritten))
    S_error1("expeditor", "error setting attributes in section of screen buffer: ~a",
               S_LastErrorString());
}

static void s_ee_clear_eos(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  DWORD ntowrite, numwritten;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  ntowrite = (csbiInfo.dwSize.X - csbiInfo.dwCursorPosition.X) +
             (csbiInfo.dwSize.X * 
               (csbiInfo.dwSize.Y - csbiInfo.dwCursorPosition.Y - 1));

  if (!FillConsoleOutputCharacter(hStdout, (TCHAR)' ',
         ntowrite, csbiInfo.dwCursorPosition, &numwritten))
    S_error1("expeditor", "error clearing section of screen buffer: ~a",
               S_LastErrorString());

  if (!FillConsoleOutputAttribute(hStdout, csbiInfo.wAttributes,
         ntowrite, csbiInfo.dwCursorPosition, &numwritten))
    S_error1("expeditor", "error setting attributes in section of screen buffer: ~a",
               S_LastErrorString());
}

static void s_ee_clear_screen(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;
  DWORD ntowrite, numwritten;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  cursor_pos.X = 0;
  cursor_pos.Y = csbiInfo.srWindow.Top;
  SetConsoleCursorPosition(hStdout, cursor_pos);

  ntowrite = csbiInfo.dwSize.X * (csbiInfo.dwSize.Y - cursor_pos.Y);

  if (!FillConsoleOutputCharacter(hStdout, (TCHAR)' ',
         ntowrite, cursor_pos, &numwritten))
    S_error1("expeditor", "error clearing section of screen buffer: ~a",
               S_LastErrorString());

  if (!FillConsoleOutputAttribute(hStdout, csbiInfo.wAttributes,
         ntowrite, cursor_pos, &numwritten))
    S_error1("expeditor", "error setting attributes in section of screen buffer: ~a",
               S_LastErrorString());
}

static void s_ee_scroll_reverse(I32 n) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  if (csbiInfo.dwCursorPosition.Y - n < 0) {
    SMALL_RECT rect;
    COORD dest;
    CHAR_INFO fill;

   /* set fill to blank so new top lines will be cleared */
    fill.Attributes = csbiInfo.wAttributes;
    fill.Char.AsciiChar = (char)' ';

   /* move lines 0 through N-n-1 down to lines n through N-1 */
    rect.Top = 0;
    rect.Bottom = csbiInfo.dwSize.Y - n - 1;
    rect.Left = 0;
    rect.Right = csbiInfo.dwSize.X - 1;
    dest.X = 0;
    dest.Y = n;
    if (!ScrollConsoleScreenBuffer(hStdout, &rect, (SMALL_RECT *)0, dest, &fill))
      S_error1("expeditor", "error scrolling screen buffer: ~a",
                 S_LastErrorString());
  } else {
    COORD cursor_pos; DWORD numwritten;

    cursor_pos.X = csbiInfo.dwCursorPosition.X;
    cursor_pos.Y = csbiInfo.dwCursorPosition.Y - n;
    SetConsoleCursorPosition(hStdout, cursor_pos);

    if (!FillConsoleOutputCharacter(hStdout, (TCHAR)' ',
           csbiInfo.dwSize.X * n, cursor_pos, &numwritten))
      S_error1("expeditor", "error clearing section of screen buffer: ~a",
                 S_LastErrorString());

    if (!FillConsoleOutputAttribute(hStdout, csbiInfo.wAttributes,
           csbiInfo.dwSize.X * n, cursor_pos, &numwritten))
      S_error1("expeditor", "error setting attributes in section of screen buffer: ~a",
                 S_LastErrorString());
  }
}

static void s_ee_bell(void) {
  MessageBeep(MB_OK);
}

static void s_ee_carriage_return(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 
  COORD cursor_pos;

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());
  
  cursor_pos.X = 0;
  cursor_pos.Y = csbiInfo.dwCursorPosition.Y;

  SetConsoleCursorPosition(hStdout, cursor_pos);
}

static void s_ee_line_feed(void) {
  CONSOLE_SCREEN_BUFFER_INFO csbiInfo; 

  fflush(stdout);

  if (!GetConsoleScreenBufferInfo(hStdout, &csbiInfo))
    S_error1("expeditor", "error getting console info: ~a",
               S_LastErrorString());

  if (csbiInfo.dwCursorPosition.Y == (csbiInfo.dwSize.Y - 1)) {
    SMALL_RECT rect;
    COORD dest;
    CHAR_INFO fill;

   /* set fill to blank so new bottom line will be cleared */
    fill.Attributes = csbiInfo.wAttributes;
    fill.Char.AsciiChar = (char)' ';

   /* move lines 1 through N-1 up to lines 0 through N-2 */
    rect.Top = 1;
    rect.Bottom = csbiInfo.dwSize.Y - 1;
    rect.Left = 0;
    rect.Right = csbiInfo.dwSize.X - 1;
    dest.X = 0;
    dest.Y = 0;
    if (!ScrollConsoleScreenBuffer(hStdout, &rect, (SMALL_RECT *)0, dest, &fill))
      S_error1("expeditor", "error scrolling screen buffer: ~a",
                 S_LastErrorString());
  } else {
    COORD cursor_pos;

    cursor_pos.X = csbiInfo.dwCursorPosition.X;
    cursor_pos.Y = csbiInfo.dwCursorPosition.Y + 1;
    SetConsoleCursorPosition(hStdout, cursor_pos);
  }
}

static ptr s_ee_get_clipboard(void) {
  ptr x = S_G.null_string;

  if (OpenClipboard((HWND)0)) {
    HANDLE h = GetClipboardData(CF_UNICODETEXT);
    if (h != NULL) {
      wchar_t *w = (wchar_t*)GlobalLock(h);
      if (w != NULL) {
        char *s = Swide_to_utf8(w);
        x = Sstring_utf8(s, -1);
        free(s);
        GlobalUnlock(h);
      }
    }
    CloseClipboard();
  }

  return x;
}

static int ee_write_console(const WCHAR *units, DWORD count) {
  DWORD n;
  CONSOLE_SCREEN_BUFFER_INFO pre_info, post_info;

  GetConsoleScreenBufferInfo(hStdout, &pre_info);

  WriteConsoleW(hStdout, units, count, &n, NULL);

  GetConsoleScreenBufferInfo(hStdout, &post_info);

  if (post_info.dwCursorPosition.X == post_info.dwSize.X-1) {
    /* We don't know whether the cursor advanced as much as it would
       earlier in the line, so return -128 to mean "unknown". */
    return -128;
  }

  return post_info.dwCursorPosition.X - pre_info.dwCursorPosition.X;
}

static int s_ee_write_char(wchar_t c) {
  WCHAR unit = c;
  return ee_write_console(&unit, 1);
}

static int s_ee_write_char_scalar(U32 scalar) {
  WCHAR units[2];
  DWORD count = 1;

  if (scalar > 0x10ffff || (scalar >= 0xd800 && scalar < 0xe000))
    scalar = 0xfffd;

  if (scalar < 0x10000) {
    units[0] = (WCHAR)scalar;
  } else {
    scalar -= 0x10000;
    units[0] = (WCHAR)(0xd800 + (scalar >> 10));
    units[1] = (WCHAR)(0xdc00 + (scalar & 0x3ff));
    count = 2;
  }

  return ee_write_console(units, count);
}

static int s_ee_char_width_scalar(UNUSED U32 scalar)
{
  /* There's no `wcwidth` on Windows. An editor can gather results
     from `s_ee_write_char_scalar`, though. */
  return 1;
}

static int foreground_colors[] =
  { 0, /* Black = 0 */
    FOREGROUND_RED, /* Red = 1 */
    FOREGROUND_GREEN, /* Green = ... */
    FOREGROUND_RED | FOREGROUND_GREEN, /* Yellow */
    FOREGROUND_BLUE, /* Blue */
    FOREGROUND_RED | FOREGROUND_BLUE, /* Magenta */
    FOREGROUND_GREEN | FOREGROUND_BLUE, /* Cyan */
    FOREGROUND_RED | FOREGROUND_GREEN | FOREGROUND_BLUE, /* Light gray */
    FOREGROUND_INTENSITY, /* Dark gray */
    FOREGROUND_RED | FOREGROUND_INTENSITY, /* Light red */
    FOREGROUND_GREEN | FOREGROUND_INTENSITY, /* Light green*/
    FOREGROUND_RED | FOREGROUND_GREEN | FOREGROUND_INTENSITY, /* Yellow */
    FOREGROUND_BLUE | FOREGROUND_INTENSITY, /* Blue */
    FOREGROUND_RED | FOREGROUND_BLUE | FOREGROUND_INTENSITY, /* Magenta */
    FOREGROUND_GREEN | FOREGROUND_BLUE | FOREGROUND_INTENSITY, /* Cyan */
    FOREGROUND_RED | FOREGROUND_GREEN | FOREGROUND_BLUE | FOREGROUND_INTENSITY, /* Light gray */
  };

static int background_colors[] =
  { 0, /* Black = 0 */
    BACKGROUND_RED, /* Red = 1 */
    BACKGROUND_GREEN, /* Green = ... */
    BACKGROUND_RED | BACKGROUND_GREEN, /* Yellow */
    BACKGROUND_BLUE, /* Blue */
    BACKGROUND_RED | BACKGROUND_BLUE, /* Magenta */
    BACKGROUND_GREEN | BACKGROUND_BLUE, /* Cyan */
    BACKGROUND_RED | BACKGROUND_GREEN | BACKGROUND_BLUE, /* Light gray */
    BACKGROUND_INTENSITY, /* Dark gray */
    BACKGROUND_RED | BACKGROUND_INTENSITY, /* Light red */
    BACKGROUND_GREEN | BACKGROUND_INTENSITY, /* Light green*/
    BACKGROUND_RED | BACKGROUND_GREEN | BACKGROUND_INTENSITY, /* Yellow */
    BACKGROUND_BLUE | BACKGROUND_INTENSITY, /* Blue */
    BACKGROUND_RED | BACKGROUND_BLUE | BACKGROUND_INTENSITY, /* Magenta */
    BACKGROUND_GREEN | BACKGROUND_BLUE | BACKGROUND_INTENSITY, /* Cyan */
    BACKGROUND_RED | BACKGROUND_GREEN | BACKGROUND_BLUE | BACKGROUND_INTENSITY, /* Light gray */
  };

static int initial_colors_set = 0;
static int current_foreground, initial_foreground;
static int current_background, initial_background;

static void s_ee_set_color(int color_id, IBOOL background) {
  if (!initial_colors_set) {
    CONSOLE_SCREEN_BUFFER_INFO info;
    int i;
    GetConsoleScreenBufferInfo(hStdout, &info);
    for (i = 0; i < 16; i++) {
      if ((info.wAttributes & 0xf) == foreground_colors[i])
        initial_foreground = i;
      if ((info.wAttributes & 0xf0) == background_colors[i])
        initial_background = i;
    }
    initial_colors_set = 1;
    current_foreground = initial_foreground;
    current_background = initial_background;
  }

  if (color_id < 0) {
    current_foreground = initial_foreground;
    current_background = initial_background;
  } else if (background)
    current_background = color_id;
  else
    current_foreground = color_id;

  SetConsoleTextAttribute(hStdout, (foreground_colors[current_foreground]
                                    | background_colors[current_background]));
}

#else /* WIN32 */

#ifdef DISABLE_CURSES
# include "nocurses.h"
#elif defined(SOLARIS)
# define NCURSES_CONST
# define CHTYPE int
# include </usr/include/curses.h>
# include </usr/include/term.h>
#elif defined(__DragonFly__)
# include <ncurses/curses.h>
# include <ncurses/term.h>
#else
# include <curses.h>
# include <term.h>
#endif
#include <termios.h>
#include <signal.h>
#include <fcntl.h>
#include <poll.h>
#include <sys/ioctl.h>
#include <wchar.h>
#include <locale.h>
#if defined(__linux__)
# include <unistd.h>
# include <time.h>
#endif
#if !defined(__GLIBC__) && !defined(__COSMOPOLITAN__) && !defined(__OpenBSD__) && !defined(__NetBSD__) && !defined(__linux__) && !defined(__HAIKU__) && !defined(__EMSCRIPTEN__) && !defined(NO_USELOCALE)
# include <xlocale.h>
#endif

#if (defined(__gnu_hurd__) || defined(__linux__)) && !defined(_XOPEN_SOURCE)
extern int wcwidth(wchar_t);
#endif

#if defined(TIOCGWINSZ) && defined(SIGWINCH) && defined(EINTR)
# define HANDLE_SIGWINCH
#endif

/* locally defined functions */
static int eeputc(tputsputcchar c);
#ifdef HANDLE_SIGWINCH
static void handle_sigwinch(int sig);
#endif

#ifdef HANDLE_SIGWINCH
static volatile sig_atomic_t winched = 0;
static void handle_sigwinch(UNUSED int sig) {
  winched = 1; 
}
#endif

#define STDIN_FD 0
#define STDOUT_FD 1

static IBOOL disable_auto_margin = 0, avoid_last_column = 0;
#ifndef NO_USELOCALE
static locale_t term_width_locale;
#endif

static IBOOL s_ee_init_term(iptr in, iptr out) {
  int errret;
#if defined(SCHEME_PORTABLE_TERM) && !defined(DISABLE_CURSES)
  const char *term_env;
#else
# define term_env NULL
#endif

  if (in == -1) in = STDIN_FD;
  if (out == -1) out = STDOUT_FD;

  /* uses C library with stdout and stderr */
  if (in != STDIN_FD) return 0;
  if (out != STDOUT_FD) return 0;
  
  if (init_status != -1) return init_status;

#if defined(SCHEME_PORTABLE_TERM) && !defined(DISABLE_CURSES)
  /* avoid problems with statically linked ncurses running on newer */
  term_env = getenv("TERM");
  if (term_env && !strcmp(term_env, "xterm-256color"))
    term_env = "xterm";
  else
    term_env = NULL;
#endif

  if (isatty(STDIN_FD)
      && isatty(STDOUT_FD)
      && setupterm((char *)term_env, STDOUT_FD, &errret) != ERR
/* assuming here and in our optproc definitions later that the names of
   missing capabilities are set to NULL, although this does not appear
   to be documented */
      && cursor_up
      && cursor_down
      && cursor_left
      && cursor_right
      && clr_eol
      && clr_eos
      && clear_screen
      && scroll_reverse
      && carriage_return) {
    if (auto_right_margin) {
     /* terminal automatically wraps.  safest to disable if possible */
      if (exit_am_mode && enter_am_mode) {
        disable_auto_margin = 1;
        avoid_last_column = 0;
     /* can't disable automatic margins, but eat_newline_glitch is set.
        may still be okay, since we never write past the last column,
        and the automatic newline should be emitted only if we do.  but
        see hack in s_ee_enter_am_mode */
      } else if (eat_newline_glitch) {
        disable_auto_margin = 0;
        avoid_last_column = 0;
      } else {
        disable_auto_margin = 0;
        avoid_last_column = 1;
      }
    } else {
      disable_auto_margin = 0;
      avoid_last_column = 0;
    }

#ifdef HANDLE_SIGWINCH
    struct sigaction act;

    sigemptyset(&act.sa_mask);

    act.sa_flags = 0;
    act.sa_handler = handle_sigwinch;
    sigaction(SIGWINCH, &act, (struct sigaction *)0);
#endif

#ifndef NO_USELOCALE
    /* Only wcwidth needs a locale. The terminal stream is always UTF-8. */
    term_width_locale = newlocale(LC_CTYPE_MASK, "C.UTF-8", NULL);
    if (!term_width_locale)
      term_width_locale = newlocale(LC_CTYPE_MASK, "en_US.UTF-8", NULL);
    if (!term_width_locale)
      term_width_locale = newlocale(LC_CTYPE_MASK, "UTF-8", NULL);
#endif

    init_status = 1;
  } else {
    init_status = 0;
  }

  return init_status;
}

enum { EE_READ_NOT_READY = -2 };

static int ee_read_byte(IBOOL blockp, unsigned char *byte) {
  int fd = STDIN_FD;
  int flags_to_restore = -1;
  int n, read_errno;
#ifdef PTHREADS
  ptr tc = get_thread_context();
  IBOOL can_deactivate = DISABLECOUNT(tc) == FIX(0);
#endif

  if (!blockp
#ifdef PTHREADS
      || can_deactivate
#endif
     ) {
    int flags = fcntl(fd, F_GETFL, 0);

    if (flags < 0) return -1;
    if (!(flags & NOBLOCK)) {
      if (fcntl(fd, F_SETFL, flags | NOBLOCK) < 0) return -1;
      flags_to_restore = flags;
    }
  }

  n = READ(fd, byte, 1);
  read_errno = errno;
  if (flags_to_restore >= 0) {
    int status;
    do {
      status = fcntl(fd, F_SETFL, flags_to_restore);
    } while (status < 0 && errno == EINTR);
    if (status < 0) return -1;
  }

  if (n < 0 && (read_errno == EAGAIN || read_errno == EWOULDBLOCK)) {
    if (!blockp) return EE_READ_NOT_READY;
#ifdef PTHREADS
    if (can_deactivate) deactivate_thread(tc);
#endif
    if (flags_to_restore >= 0) {
      n = READ(fd, byte, 1);
    } else {
      /* Keep inherited nonblocking mode while waiting for input. */
      struct pollfd pfd = {fd, POLLIN, 0};
      do {
        n = poll(&pfd, 1, -1);
        if (n <= 0) break;
        n = READ(fd, byte, 1);
      } while (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK));
    }
    read_errno = errno;
#ifdef PTHREADS
    if (can_deactivate) reactivate_thread(tc);
#endif
  }

  errno = read_errno;
  return n;
}

/* returns char, eof, #t (winched), or #f (nothing ready), the latter
   only if blockp is false */
static ptr s_ee_read_char(IBOOL blockp) {
  /* A partial UTF-8 sequence survives resize and nonblocking reads. */
  static U32 scalar;
  static int remaining;
  static unsigned char lower, upper;
  static int pending_byte = -1;

  for (;;) {
    unsigned char byte;

#ifdef HANDLE_SIGWINCH
    if (winched) { winched = 0; return Strue; }
#endif
    if (pending_byte >= 0) {
      byte = pending_byte;
      pending_byte = -1;
    } else {
      int n = ee_read_byte(blockp, &byte);
      if (n == EE_READ_NOT_READY) return Sfalse;
      if (n < 0) {
        if (errno == EINTR) continue;
        remaining = 0;
        S_error1("expeditor", "error reading from console: ~a", S_strerror(errno));
        return Svoid;
      }
      if (n == 0) {
        if (remaining != 0) {
          remaining = 0;
          return Schar(0xfffd);
        }
        return Seof_object;
      }
    }

    if (remaining != 0) {
      if (byte < lower || byte > upper) {
        /* Replace the malformed prefix and read this byte again as a lead. */
        remaining = 0;
        pending_byte = byte;
        return Schar(0xfffd);
      }
      scalar = (scalar << 6) | (byte & 0x3f);
      if (--remaining == 0) return Schar(scalar);
      lower = 0x80;
      upper = 0xbf;
    } else {
      if (byte < 0x80) return Schar(byte);

      /* Restrict the second byte to exclude overlong encodings, surrogates
         and values beyond U+10FFFF. */
      lower = 0x80;
      upper = 0xbf;
      if (byte >= 0xc2 && byte <= 0xdf) {
        scalar = byte & 0x1f;
        remaining = 1;
      } else if (byte >= 0xe0 && byte <= 0xef) {
        scalar = byte & 0x0f;
        remaining = 2;
        if (byte == 0xe0) lower = 0xa0;
        if (byte == 0xed) upper = 0x9f;
      } else if (byte >= 0xf0 && byte <= 0xf4) {
        scalar = byte & 0x07;
        remaining = 3;
        if (byte == 0xf0) lower = 0x90;
        if (byte == 0xf4) upper = 0x8f;
      } else {
        return Schar(0xfffd);
      }
    }
  }
}

/* returns a pair of positive integers */
static ptr s_ee_get_screen_size(void) {
  static INT ee_rows = 0;
  static INT ee_cols = 0;

#ifdef TIOCGWINSZ
  struct winsize ws;
  if (ioctl(STDOUT_FD, TIOCGWINSZ, &ws) == 0) {
    if (ws.ws_row > 0) ee_rows = ws.ws_row;
    if (ws.ws_col > 0) ee_cols = ws.ws_col;
  }
#ifdef MACOSX
  static IBOOL tried_resize = 0;
 /* attempt to work around 10.6 tty driver / xterm bug */
  if (ee_rows == 0 && ee_cols == 0 && !tried_resize) {
    SYSTEM("exec /usr/X11/bin/resize >& /dev/null");
    tried_resize = 1;
    return s_ee_get_screen_size();
  }
#endif /* MACOSX */
#endif /* TIOCGWINSZ */

  if (ee_rows == 0) {
    char *s, *endp;
    if ((s = getenv("LINES")) != NULL) {
      INT n = (int)strtol(s, &endp, 10);
      if (n > 0 && *endp == '\0') ee_rows = n;
    }
    if (ee_rows == 0) ee_rows = lines > 0 ? lines : 24;
  }

  if (ee_cols == 0) {
    char *s, *endp;
    if ((s = getenv("COLUMNS")) != NULL) {
      INT n = (int)strtol(s, &endp, 10);
      if (n > 0 && *endp == '\0') ee_cols = n;
    }
    if (ee_cols == 0) ee_cols = columns > 0 ? columns : 80;
  }

  return Scons(Sinteger(ee_rows), Sinteger(ee_cols > 1 && avoid_last_column ? ee_cols - 1 : ee_cols));
}

static int eeputc(tputsputcchar c) {
  return putchar(c);
}

static struct termios orig_termios;

static void attr_error (const char *who) {
  char buf[256];
  ptr msg = S_strerror(errno);
  if (msg != Sfalse) {
    snprintf(buf, sizeof(buf), "error entering %s mode: ~a", who);
    S_error1("expeditor", buf, msg);
  } else {
    snprintf(buf, sizeof(buf), "error entering %s mode: ~a", who);
    S_error("expeditor", buf);
  }
}

static void get_stdin_attr (struct termios *t, const char *who) {
  while (tcgetattr(STDIN_FD, t) != 0) {
    if (errno != EINTR)
      attr_error(who);
  }
}

static void set_stdin_attr (struct termios *t, const char *who) {
  while (tcsetattr(STDIN_FD, TCSADRAIN, t) != 0) {
    if (errno != EINTR)
      attr_error(who);
  }
}

static void s_ee_raw(void) {
  struct termios new_termios;
  get_stdin_attr(&orig_termios, "raw");
  
  new_termios = orig_termios;

 /* essentially want "stty raw -echo".  the appropriate flags to accomplish
    this were determined by studying the gnu/linux stty and termios man
    pages, with particular attention to the cfmakeraw function. */
  new_termios.c_iflag &= ~(IGNBRK|BRKINT|PARMRK|INPCK|ISTRIP
                            |INLCR|IGNCR|ICRNL|IXON);
  new_termios.c_oflag &= ~(OPOST);
  new_termios.c_lflag &= ~(ISIG|ICANON|ECHO|IEXTEN);
  new_termios.c_cflag &= ~(CSIZE|PARENB);
  new_termios.c_cflag |= CS8;
  new_termios.c_cc[VMIN] = 1;
  new_termios.c_cc[VTIME] = 0;

  set_stdin_attr(&new_termios, "raw");
}

static void s_ee_noraw(void) {
  set_stdin_attr(&orig_termios, "noraw");
}

static void s_ee_postoutput(void) {
  struct termios new_termios;
  get_stdin_attr(&new_termios, "postoutput");

  new_termios.c_oflag |= OPOST;

  set_stdin_attr(&new_termios, "postoutput");
}

static void s_ee_nopostoutput(void) {
  struct termios new_termios;
  get_stdin_attr(&new_termios, "nopostoutput");

  new_termios.c_oflag &= (~OPOST);

  set_stdin_attr(&new_termios, "nopostoutput");
}

static void s_ee_signal(void) {
  struct termios new_termios;
  get_stdin_attr(&new_termios, "signal");

  new_termios.c_lflag |= ISIG;

  set_stdin_attr(&new_termios, "signal");
}

static void s_ee_nosignal(void) {
  struct termios new_termios;
  get_stdin_attr(&new_termios, "nosignal");

  new_termios.c_lflag &= (~ISIG);

  set_stdin_attr(&new_termios, "nosignal");
}

static IBOOL s_ee_delayed_wrap(void) {
  return auto_right_margin && eat_newline_glitch;
}

static void s_ee_enter_am_mode(void) {
  if (disable_auto_margin) {
    tputs(enter_am_mode, 1, eeputc);
   /* flush to minimize time span when automatic margins are disabled */
    fflush(stdout);
  } else if (eat_newline_glitch) {
   /* hack: try to prevent terminal from eating subsequent cr or lf.
      assumes we've just written to last column.  probably works only
      for vt100 interpretation of eat_newline_glitch/xn/xenl flag. */
    tputs(cursor_left, 1, eeputc);
    tputs(cursor_right, 1, eeputc);
  }
}

static void s_ee_exit_am_mode(void) {
  if (disable_auto_margin) {
    tputs(exit_am_mode, 1, eeputc);
  }
}

static void s_ee_pause(void) { /* used to handle ^Z */
  fflush(stdout);
  kill(0, SIGTSTP);
}

static void s_ee_nanosleep(U32 secs, U32 nanosecs) {
  struct timespec ts;
  ts.tv_sec = secs;
  ts.tv_nsec = nanosecs;
  nanosleep(&ts, (struct timespec *)0);
}

static void s_ee_up(I32 n) {
  while (n--) tputs(cursor_up, 1, eeputc);
}

static void s_ee_down(I32 n) {
  while (n--) tputs(cursor_down, 1, eeputc);
}

static void s_ee_left(I32 n) {
  while (n--) tputs(cursor_left, 1, eeputc);
}

static void s_ee_right(I32 n) {
  while (n--) tputs(cursor_right, 1, eeputc);
}

static void s_ee_clear_eol(void) {
  tputs(clr_eol, 1, eeputc);
}

static void s_ee_clear_eos(void) {
  tputs(clr_eos, 1, eeputc);
}

static void s_ee_clear_screen(void) {
  tputs(clear_screen, 1, eeputc);
}

static void s_ee_scroll_reverse(I32 n) {
 /* moving up from an entry that was only partially displayed,
    scroll-reverse may be called when cursor isn't at the top line of
    the screen, in which case we hope it will move up by one line.
    in this case, which we have no way of distinguishing from the normal
    case, scroll-reverse needs to clear the line explicitly */
  while (n--) {
    tputs(scroll_reverse, 1, eeputc);
    tputs(clr_eol, 1, eeputc);
  }
}

static void s_ee_bell(void) {
  tputs(bell, 1, eeputc);
}

static void s_ee_carriage_return(void) {
  tputs(carriage_return, 1, eeputc);
}

/* move-line-down doesn't scroll the screen when performed on the last
   line on the freebsd and openbsd consoles.  the official way to scroll
   the screen is to use scroll-forward (ind), but ind is defined only
   at the bottom left corner of the screen, and we don't always know
   where the bottom of the screen actually is.  so we write a line-feed
   (newline) character and hope that will do the job. */
static void s_ee_line_feed(void) {
  putchar(0x0a);
}

#ifdef LIBX11
#include <dlfcn.h>
#include <X11/Xlib.h>
#include <X11/Xatom.h>
#include <sys/select.h>

static int (*pXGetWindowProperty)(Display *, Window, Atom, long, long, Bool, Atom, Atom *, int *, unsigned long *, unsigned long *, unsigned char **);
static int (*pXFree)(void *);

/* Return #f for an unavailable property, leaving an empty string as a valid selection. */
static ptr x11_read_selection(Display *d, Window w, Atom property, Atom encoding, Bool delete_property) {
  Atom type;
  int format;
  unsigned long items, bytes, remaining;
  unsigned char *buf = NULL;
  ptr p = Sfalse;

  if (pXGetWindowProperty(d, w, property, 0, 0, False, encoding,
                         &type, &format, &items, &bytes, &buf) == Success
      && type == encoding && format == 8) {
    /* XGetWindowProperty takes a length in 32-bit units, even for 8-bit text. */
    long length = bytes / 4 + (bytes % 4 != 0);
    if (buf != NULL) pXFree(buf);
    buf = NULL;
    if (pXGetWindowProperty(d, w, property, 0, length, delete_property, encoding,
                           &type, &format, &items, &remaining, &buf) == Success
        && type == encoding && format == 8 && remaining == 0
        && items <= ((uptr)-1 >> 1)) {
      if (encoding == XA_STRING) {
        p = S_string(NULL, (iptr)items);
        for (unsigned long i = 0; i < items; i += 1)
          Sstring_set(p, i, buf[i]);
      } else {
        p = Sstring_utf8((const char *)buf, (iptr)items);
      }
    }
  }
  if (buf != NULL) pXFree(buf);
  return p;
}
#endif /* LIBX11 */

static ptr s_ee_get_clipboard(void) {
#ifdef LIBX11
  static enum {UNINITIALIZED, INITIALIZED, FAILED} status = UNINITIALIZED;
  static int (*pXConvertSelection)(Display *, Atom, Atom, Atom, Window, Time);
  static int (*pXDeleteProperty)(Display *, Window, Atom);
  static int (*pXFlush)(Display *);
  static int (*pXPending)(Display *display);
  static int (*pXNextEvent)(Display *, XEvent *);

  static Display *D;
  static Window R, W;
  static Atom utf8_string;
#endif /* LIBX11 */

  ptr p = Sfalse;

#ifdef LIBX11
  if (status == UNINITIALIZED) {
    char *display_name;
    void *handle;
    Display *(*pXOpenDisplay)(char *);
    Window (*pXDefaultRootWindow)(Display *);
    Window (*pXCreateSimpleWindow)(Display *, Window, int, int, unsigned int, unsigned int, unsigned int, unsigned long, unsigned long);
    Atom (*pXInternAtom)(Display *, const char *, Bool);

    status = (display_name = getenv("DISPLAY"))
          && (handle = dlopen(LIBX11, RTLD_NOW))
          && (pXOpenDisplay = (Display *(*)(char *display_name))dlsym(handle, "XOpenDisplay"))
          && (pXDefaultRootWindow = (Window (*)(Display *))dlsym(handle, "XDefaultRootWindow"))
          && (pXCreateSimpleWindow = (Window (*)(Display *, Window, int, int, unsigned int, unsigned int, unsigned int, unsigned long, unsigned long))dlsym(handle, "XCreateSimpleWindow"))
          && (pXInternAtom = (Atom (*)(Display *, const char *, Bool))dlsym(handle, "XInternAtom"))
          && (pXConvertSelection = (int (*)(Display *, Atom, Atom, Atom, Window, Time))dlsym(handle, "XConvertSelection"))
          && (pXDeleteProperty = (int (*)(Display *, Window, Atom))dlsym(handle, "XDeleteProperty"))
          && (pXFlush = (int (*)(Display *))dlsym(handle, "XFlush"))
          && (pXPending = (int (*)(Display *display))dlsym(handle, "XPending"))
          && (pXNextEvent = (int (*)(Display *, XEvent *))dlsym(handle, "XNextEvent"))
          && (pXGetWindowProperty = (int (*)(Display *, Window, Atom, long, long, Bool, Atom, Atom *, int *, unsigned long *, unsigned long *, unsigned char **))dlsym(handle, "XGetWindowProperty"))
          && (pXFree = (int (*)(void *))dlsym(handle, "XFree"))
          && (D = pXOpenDisplay(display_name))
          && (R = pXDefaultRootWindow(D))
          && (utf8_string = pXInternAtom(D, "UTF8_STRING", False)) != None
          && (W = pXCreateSimpleWindow(D, R, 0, 0, 1, 1, 0, 0, 0))
       ? INITIALIZED : FAILED;
  }

  if (status == INITIALIZED) {
    XEvent XE;
    Atom target = utf8_string;
    int timeout;

   /* flush late arrivals from previous requests, if any */
    while (pXPending(D)) pXNextEvent(D, &XE);

   /* The owner must see an absent property at the start of each conversion. */
    pXDeleteProperty(D, W, target);
    pXConvertSelection(D, XA_PRIMARY, target, target, W, CurrentTime);

   /* mini event loop to catch response, if any */
    timeout = 20; /* wait two seconds, 100ms at a time */
    for (;;) {
      if (pXPending(D)) {
        pXNextEvent(D, &XE);
        if (XE.type == SelectionNotify && XE.xselection.requestor == W
            && XE.xselection.selection == XA_PRIMARY && XE.xselection.target == target) {
          Atom property = XE.xselection.property;
          if (property == target)
            p = x11_read_selection(D, W, property, target, True);
          if (p != Sfalse) break;
          pXDeleteProperty(D, W, target);
          if (target == XA_STRING) {
            if (property == None)
              p = x11_read_selection(D, R, XA_CUT_BUFFER0, XA_STRING, False);
            break;
          }
          target = XA_STRING;
          pXDeleteProperty(D, W, target);
          pXConvertSelection(D, XA_PRIMARY, target, target, W, CurrentTime);
        }
      } else {
        int xfd;
        fd_set rfds;
        struct timeval tv;

        if (timeout == 0) {
          pXDeleteProperty(D, W, target);
          break;
        }
        xfd = ConnectionNumber(D);
        FD_ZERO(&rfds);
        FD_SET(xfd, &rfds);
        tv.tv_sec = 0;
        tv.tv_usec = 100*1000;
        select(xfd+1, &rfds, NULL, NULL, &tv);
        timeout -= 1;
      }
    }
    pXFlush(D);
  }
#endif /* LIBX11 */

#ifdef MACOSX
  if (p == Sfalse) {
    /* pbpaste chooses its output encoding from the locale. */
    FILE *f = popen("LC_ALL=en_US.UTF-8 /usr/bin/pbpaste", "r");
    if (f != NULL) {
      char buf[1024], *data = NULL;
      const size_t max_length = (uptr)-1 >> 1;
      size_t capacity = 0, length = 0, n;
      int complete;

      while ((n = fread(buf, 1, sizeof(buf), f)) != 0) {
        if (length > max_length - n) break;
        if (length + n > capacity) {
          size_t new_capacity = capacity == 0 ? sizeof(buf) : capacity * 2;
          char *new_data = realloc(data, new_capacity);
          if (new_data == NULL) break;
          data = new_data;
          capacity = new_capacity;
        }
        memcpy(data + length, buf, n);
        length += n;
      }
      complete = n == 0 && !ferror(f);
      if (pclose(f) == 0 && complete && length != 0)
        p = Sstring_utf8(data, (iptr)length);
      free(data);
    }
  }
#endif /* MACOSX */

  return p == Sfalse ? S_G.null_string : p;
}

static int s_ee_write_char(wchar_t wch) {
  return s_ee_write_char_scalar((U32)wch);
}

static int s_ee_write_char_scalar(U32 scalar) {
  unsigned char buf[4];
  size_t n;

  if (scalar > 0x10ffff || (scalar >= 0xd800 && scalar <= 0xdfff))
    scalar = 0xfffd;

  if (scalar < 0x80) {
    buf[0] = scalar;
    n = 1;
  } else if (scalar < 0x800) {
    buf[0] = 0xc0 | (scalar >> 6);
    buf[1] = 0x80 | (scalar & 0x3f);
    n = 2;
  } else if (scalar < 0x10000) {
    buf[0] = 0xe0 | (scalar >> 12);
    buf[1] = 0x80 | ((scalar >> 6) & 0x3f);
    buf[2] = 0x80 | (scalar & 0x3f);
    n = 3;
  } else {
    buf[0] = 0xf0 | (scalar >> 18);
    buf[1] = 0x80 | ((scalar >> 12) & 0x3f);
    buf[2] = 0x80 | ((scalar >> 6) & 0x3f);
    buf[3] = 0x80 | (scalar & 0x3f);
    n = 4;
  }

  fwrite(buf, 1, n, stdout);
  return s_ee_char_width_scalar(scalar);
}

static int s_ee_char_width_scalar(U32 scalar)
{
  wchar_t wch = (wchar_t)scalar;
#ifndef NO_USELOCALE
  if (term_width_locale) {
#ifdef USE_WCWIDTH_L
    return wcwidth_l(wch, term_width_locale);
#else
    locale_t old = uselocale(term_width_locale);
    int width = wcwidth(wch);
    uselocale(old);
    return width;
#endif
  }
#endif
  return wcwidth(wch);
}

/* see Windows s_ee_set_color for color-index meanings */
static void s_ee_set_color(int color_id, IBOOL background) {
  char buf[6];
  int len = 5;
  memcpy(buf, "\033[__m", len);
  if (color_id < 0) {
    buf[2] = '0';
    buf[3] = 'm';
    len = 4;
  } else if (background && (color_id > 8)) {
    buf[2] = '1';
    buf[3] = '0';
    buf[4] = '0' + (color_id & 0x7);
    buf[5] = 'm';
    len = 6;
  } else {
    buf[2] = ((color_id > 8) ? '9' : (background ? '4' : '3'));
    buf[3] = '0' + (color_id & 0x7);
  }
  fwrite(buf, 1, len, stdout);
}

#endif /* WIN32 */

static int s_ee_char_width(wchar_t wch) {
  return s_ee_char_width_scalar((U32)wch);
}

static void s_ee_flush(void) {
  fflush(stdout);
}

static ptr s_ee_pending_winch() {
#ifdef HANDLE_SIGWINCH
  return winched ? Strue : Sfalse;
#else
  return Sfalse;
#endif
}

void S_expeditor_init(void) {
  Sforeign_symbol("(cs)ee_init_term", (void *)s_ee_init_term);
  Sforeign_symbol("(cs)ee_read_char", (void *)s_ee_read_char);
  Sforeign_symbol("(cs)ee_pending_winch", (void *)s_ee_pending_winch);
  /* Keep the wchar_t entry points for clients such as Racket CS. */
  Sforeign_symbol("(cs)ee_write_char", (void *)s_ee_write_char);
  Sforeign_symbol("(cs)ee_char_width", (void *)s_ee_char_width);
  Sforeign_symbol("(cs)ee_write_char_scalar", (void *)s_ee_write_char_scalar);
  Sforeign_symbol("(cs)ee_char_width_scalar", (void *)s_ee_char_width_scalar);
  Sforeign_symbol("(cs)ee_set_color", (void *)s_ee_set_color);
  Sforeign_symbol("(cs)ee_flush", (void *)s_ee_flush);
  Sforeign_symbol("(cs)ee_get_screen_size", (void *)s_ee_get_screen_size);
  Sforeign_symbol("(cs)ee_raw", (void *)s_ee_raw);
  Sforeign_symbol("(cs)ee_noraw", (void *)s_ee_noraw);
  Sforeign_symbol("(cs)ee_postoutput", (void *)s_ee_postoutput);
  Sforeign_symbol("(cs)ee_nopostoutput", (void *)s_ee_nopostoutput);
  Sforeign_symbol("(cs)ee_signal", (void *)s_ee_signal);
  Sforeign_symbol("(cs)ee_nosignal", (void *)s_ee_nosignal);
  Sforeign_symbol("(cs)ee_enter_am_mode", (void *)s_ee_enter_am_mode);
  Sforeign_symbol("(cs)ee_delayed_wrap", (void *)s_ee_delayed_wrap);
  Sforeign_symbol("(cs)ee_exit_am_mode", (void *)s_ee_exit_am_mode);
  Sforeign_symbol("(cs)ee_set_color", (void *)s_ee_set_color);
  Sforeign_symbol("(cs)ee_pause", (void *)s_ee_pause);
  Sforeign_symbol("(cs)ee_nanosleep", (void *)s_ee_nanosleep);
  Sforeign_symbol("(cs)ee_get_clipboard", (void *)s_ee_get_clipboard);
  Sforeign_symbol("(cs)ee_up", (void *)s_ee_up);
  Sforeign_symbol("(cs)ee_down", (void *)s_ee_down);
  Sforeign_symbol("(cs)ee_left", (void *)s_ee_left);
  Sforeign_symbol("(cs)ee_right", (void *)s_ee_right);
  Sforeign_symbol("(cs)ee_clr_eol", (void *)s_ee_clear_eol);
  Sforeign_symbol("(cs)ee_clr_eos", (void *)s_ee_clear_eos);
  Sforeign_symbol("(cs)ee_clear_screen", (void *)s_ee_clear_screen);
  Sforeign_symbol("(cs)ee_scroll_reverse", (void *)s_ee_scroll_reverse);
  Sforeign_symbol("(cs)ee_bell", (void *)s_ee_bell);
  Sforeign_symbol("(cs)ee_carriage_return", (void *)s_ee_carriage_return);
  Sforeign_symbol("(cs)ee_line_feed", (void *)s_ee_line_feed);
}

#endif /* FEATURE_EXPEDITOR */
