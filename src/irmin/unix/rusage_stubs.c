/*
 * Copyright (c) 2019 Zach Shipko
 * Copyright (c) 2026 Tarides <contact@tarides.com>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 */

/* Portable subset of getrusage(2), see rusage.mli. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
/* Version 2 maps GetProcessMemoryInfo to K32GetProcessMemoryInfo, which
   kernel32 exports: no need to link with psapi. */
#define PSAPI_VERSION 2
#include <psapi.h>
#else
#include <sys/time.h>
#include <sys/resource.h>
#endif

/* Allocates a [Rusage.t]. The fields are in the order of the record. */
static value alloc_rusage(double utime, double stime, int64_t maxrss,
                          int64_t minflt, int64_t majflt, int64_t inblock,
                          int64_t oublock, int64_t nvcsw, int64_t nivcsw) {
  CAMLparam0();
  CAMLlocal2(v_usage, v_field);
  v_usage = caml_alloc_tuple(9);
  /* [v_field] keeps each boxed field registered as a root until it is
     stored. This is only defensive: [Store_field] already evaluates its value
     before it reads the block. */
  v_field = caml_copy_double(utime);
  Store_field(v_usage, 0, v_field);
  v_field = caml_copy_double(stime);
  Store_field(v_usage, 1, v_field);
  v_field = caml_copy_int64(maxrss);
  Store_field(v_usage, 2, v_field);
  v_field = caml_copy_int64(minflt);
  Store_field(v_usage, 3, v_field);
  v_field = caml_copy_int64(majflt);
  Store_field(v_usage, 4, v_field);
  v_field = caml_copy_int64(inblock);
  Store_field(v_usage, 5, v_field);
  v_field = caml_copy_int64(oublock);
  Store_field(v_usage, 6, v_field);
  v_field = caml_copy_int64(nvcsw);
  Store_field(v_usage, 7, v_field);
  v_field = caml_copy_int64(nivcsw);
  Store_field(v_usage, 8, v_field);
  CAMLreturn(v_usage);
}

#ifdef _WIN32

/* [FILETIME] counts 100-nanosecond intervals. */
static double filetime_seconds(FILETIME ft) {
  ULARGE_INTEGER t;
  t.LowPart = ft.dwLowDateTime;
  t.HighPart = ft.dwHighDateTime;
  return (double)t.QuadPart / 1e7;
}

CAMLprim value irmin_unix_getrusage(value v_unit) {
  HANDLE self = GetCurrentProcess();
  FILETIME creation, exit_time, kernel, user;
  PROCESS_MEMORY_COUNTERS mem;
  (void)v_unit;
  if (!GetProcessTimes(self, &creation, &exit_time, &kernel, &user))
    caml_failwith("Rusage.get: GetProcessTimes failed");
  if (!GetProcessMemoryInfo(self, &mem, sizeof(mem)))
    caml_failwith("Rusage.get: GetProcessMemoryInfo failed");
  return alloc_rusage(filetime_seconds(user), filetime_seconds(kernel),
                      (int64_t)(mem.PeakWorkingSetSize / 1024),
                      (int64_t)mem.PageFaultCount, 0, 0, 0, 0, 0);
}

#else

static double timeval_seconds(struct timeval tv) {
  return (double)tv.tv_sec + (double)tv.tv_usec / 1e6;
}

CAMLprim value irmin_unix_getrusage(value v_unit) {
  struct rusage ru;
  int64_t maxrss;
  (void)v_unit;
  if (getrusage(RUSAGE_SELF, &ru) != 0)
    caml_failwith("Rusage.get: getrusage failed");
#ifdef __APPLE__
  /* macOS reports bytes, other systems kibibytes. */
  maxrss = (int64_t)ru.ru_maxrss / 1024;
#else
  maxrss = (int64_t)ru.ru_maxrss;
#endif
  return alloc_rusage(timeval_seconds(ru.ru_utime),
                      timeval_seconds(ru.ru_stime), maxrss,
                      (int64_t)ru.ru_minflt, (int64_t)ru.ru_majflt,
                      (int64_t)ru.ru_inblock, (int64_t)ru.ru_oublock,
                      (int64_t)ru.ru_nvcsw, (int64_t)ru.ru_nivcsw);
}

#endif
