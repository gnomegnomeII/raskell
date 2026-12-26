#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <stdarg.h>
#include <setjmp.h>
#include <ctype.h>
#include <math.h>
#include <time.h>
#include <limits.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <winsock2.h>
#include <ws2tcpip.h>
#else
#include <pthread.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <netdb.h>
#include <unistd.h>
#include <errno.h>
#include <dlfcn.h>
#include <dirent.h>
#include <sys/resource.h>
#endif

#ifdef RS_HAVE_OPENSSL
#include <openssl/ssl.h>
#include <openssl/err.h>
#include <openssl/rand.h>
#include <openssl/evp.h>
#endif

#ifdef RS_HAVE_SQLITE
#include <sqlite3.h>
#endif

typedef enum {
  RS_NIL,
  RS_INT,
  RS_FLOAT,
  RS_BOOL,
  RS_STR,
  RS_SYM,
  RS_LIST,
  RS_DICT,
  RS_FUNC,
  RS_CELL,
  RS_OBJECT
} RsTag;

typedef struct RsValue RsValue;
typedef struct RsList RsList;
typedef struct RsDict RsDict;
typedef struct RsClosure RsClosure;
typedef struct RsCell RsCell;
typedef struct RsObject RsObject;

struct RsValue {
  RsTag tag;
  int64_t i;
  double f;
  int b;
  char *s;
  size_t slen;
  RsList *list;
  RsDict *dict;
  RsClosure *fn;
  RsCell *cell;
  RsObject *obj;
};

struct RsList {
  RsValue *items;
  size_t len;
  size_t cap;
};

typedef struct {
  RsValue key;
  RsValue val;
} RsPair;

struct RsDict {
  RsPair *items;
  size_t len;
  size_t cap;
};

struct RsClosure {
  int code;
  int builtin;
  RsValue *caps;
  size_t ncaps;
  RsValue *bound;
  size_t nbound;
};

struct RsCell {
  RsValue value;
};

struct RsObject {
  RsDict *fields;
  RsValue klass;
};



typedef RsValue (*RsCodeFn)(RsValue *args, int nargs, RsClosure *closure);
extern RsCodeFn rs_code_table[];
extern int rs_code_arities[];
extern int rs_code_count;

typedef struct {
  char *data;
  size_t len;
  size_t cap;
} RsBuf;

static void rs_throw_nomem(const char *msg);
static void rs_exit_cleanup(void);

static size_t rs_live_bytes = 0;
static size_t rs_live_blocks = 0;
static size_t rs_mem_limit = (size_t)-1;
static int rs_track_on = 0;
static int rs_leak_report = 0;
static int rs_env_done = 0;
static int rs_max_depth = 50000;
static size_t rs_main_stack_margin = 0;
static size_t rs_thread_stack_margin = 262144;

#if defined(_MSC_VER) || (defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L)
static _Thread_local int rs_call_depth = 0;
#else
static int rs_call_depth = 0;
#endif

typedef struct {
  void *ptr;
  size_t size;
} RsTrackEnt;

#define RS_TRACK_TOMB ((void *)(uintptr_t)1)

static RsTrackEnt *rs_track_tbl = NULL;
static size_t rs_track_cap = 0;
static size_t rs_track_used = 0;

#if defined(_WIN32)
static CRITICAL_SECTION rs_track_mu;
static DWORD rs_stack_tls = 0;
static DWORD rs_margin_tls = 0;
#else
static pthread_mutex_t rs_track_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_key_t rs_stack_tls = 0;
static pthread_key_t rs_margin_tls = 0;
#endif

static void rs_track_lock(void) {
#if defined(_WIN32)
  EnterCriticalSection(&rs_track_mu);
#else
  pthread_mutex_lock(&rs_track_mu);
#endif
}

static void rs_track_unlock(void) {
#if defined(_WIN32)
  LeaveCriticalSection(&rs_track_mu);
#else
  pthread_mutex_unlock(&rs_track_mu);
#endif
}

static size_t rs_track_hash(const void *p) {
  size_t h = (size_t)(uintptr_t)p >> 4;
  h *= (size_t)0x9E3779B97F4A7C15;
  h ^= h >> 16;
  h *= (size_t)0x85EBCA6B;
  h ^= h >> 13;
  h *= (size_t)0xC2B2AE35;
  h ^= h >> 16;
  return h;
}

static void rs_track_grow(void) {
  RsTrackEnt *nt;
  size_t ncap = rs_track_cap * 2;
  size_t i;
  size_t nused = 0;
  nt = (RsTrackEnt *)malloc(sizeof(RsTrackEnt) * ncap);
  if (!nt) { fputs("out of memory\n", stderr); exit(1); }
  memset(nt, 0, sizeof(RsTrackEnt) * ncap);
  for (i = 0; i < rs_track_cap; i++) {
    void *p = rs_track_tbl[i].ptr;
    if (p != NULL && p != RS_TRACK_TOMB) {
      size_t j = rs_track_hash(p) & (ncap - 1);
      while (nt[j].ptr != NULL) j = (j + 1) & (ncap - 1);
      nt[j] = rs_track_tbl[i];
      nused++;
    }
  }
  free(rs_track_tbl);
  rs_track_tbl = nt;
  rs_track_cap = ncap;
  rs_track_used = nused;
}

static void rs_track_add(void *p, size_t sz) {
  size_t j;
  rs_track_lock();
  if (rs_track_tbl == NULL) {
    rs_track_cap = 1024;
    rs_track_tbl = (RsTrackEnt *)malloc(sizeof(RsTrackEnt) * rs_track_cap);
    if (!rs_track_tbl) { fputs("out of memory\n", stderr); exit(1); }
    memset(rs_track_tbl, 0, sizeof(RsTrackEnt) * rs_track_cap);
  } else if ((rs_track_used + 1) * 4 >= rs_track_cap * 3) {
    rs_track_grow();
  }
  j = rs_track_hash(p) & (rs_track_cap - 1);
  for (;;) {
    void *slot = rs_track_tbl[j].ptr;
    if (slot == NULL) {
      rs_track_tbl[j].ptr = p;
      rs_track_tbl[j].size = sz;
      rs_track_used++;
      break;
    }
    if (slot == RS_TRACK_TOMB) {
      rs_track_tbl[j].ptr = p;
      rs_track_tbl[j].size = sz;
      break;
    }
    if (slot == p) {
      rs_track_tbl[j].size = sz;
      break;
    }
    j = (j + 1) & (rs_track_cap - 1);
  }
  rs_track_unlock();
}

static int rs_track_del(void *p, size_t *out_sz) {
  size_t j;
  int found = 0;
  rs_track_lock();
  if (rs_track_tbl) {
    j = rs_track_hash(p) & (rs_track_cap - 1);
    while (rs_track_tbl[j].ptr != NULL) {
      if (rs_track_tbl[j].ptr == p) {
        if (out_sz) *out_sz = rs_track_tbl[j].size;
        rs_track_tbl[j].ptr = RS_TRACK_TOMB;
        found = 1;
        break;
      }
      j = (j + 1) & (rs_track_cap - 1);
    }
  }
  rs_track_unlock();
  return found;
}

static char *rs_stack_base_get(char *probe) {
  char *b;
#if defined(_WIN32)
  b = (char *)TlsGetValue(rs_stack_tls);
  if (!b) {
    b = probe;
    TlsSetValue(rs_stack_tls, (LPVOID)b);
  }
#else
  b = (char *)pthread_getspecific(rs_stack_tls);
  if (!b) {
    b = probe;
    pthread_setspecific(rs_stack_tls, b);
  }
#endif
  return b;
}

static size_t rs_stack_margin_get(void) {
  intptr_t m;
#if defined(_WIN32)
  m = (intptr_t)TlsGetValue(rs_margin_tls);
#else
  m = (intptr_t)pthread_getspecific(rs_margin_tls);
#endif
  if (m <= 0) return rs_thread_stack_margin;
  return (size_t)m;
}

static void rs_stack_mark(size_t margin) {
  char probe = 0;
#if defined(_WIN32)
  TlsSetValue(rs_stack_tls, (LPVOID)&probe);
  TlsSetValue(rs_margin_tls, (LPVOID)(intptr_t)margin);
#else
  pthread_setspecific(rs_stack_tls, &probe);
  pthread_setspecific(rs_margin_tls, (void *)(intptr_t)margin);
#endif
}

static void rs_env_init(void) {
  const char *s;
  if (rs_env_done) return;
  rs_env_done = 1;
  s = getenv("RASK_MEM_LIMIT");
  if (s && *s) {
    char *end = NULL;
    unsigned long long v = strtoull(s, &end, 10);
    if (end != s && v > 0 && v <= (unsigned long long)(size_t)-1) rs_mem_limit = (size_t)v;
  }
  s = getenv("RASK_LEAK_CHECK");
  if (s && strcmp(s, "1") == 0) { rs_track_on = 1; rs_leak_report = 1; }
  if (rs_mem_limit != (size_t)-1) rs_track_on = 1;
  s = getenv("RASK_MAX_DEPTH");
  if (s && *s) {
    char *end = NULL;
    long v = strtol(s, &end, 10);
    if (end != s && v > 0) {
      if (v > (long)INT_MAX) v = (long)INT_MAX;
      rs_max_depth = (int)v;
    }
  }
#if defined(_WIN32)
  rs_stack_tls = (DWORD)TlsAlloc();
  rs_margin_tls = (DWORD)TlsAlloc();
  InitializeCriticalSection(&rs_track_mu);
  rs_main_stack_margin = 524288;
#else
  if (pthread_key_create(&rs_stack_tls, NULL) != 0) rs_stack_tls = 0;
  if (pthread_key_create(&rs_margin_tls, NULL) != 0) rs_margin_tls = 0;
  {
    struct rlimit rl;
    if (getrlimit(RLIMIT_STACK, &rl) == 0 && rl.rlim_cur != RLIM_INFINITY && rl.rlim_cur > (rlim_t)(256 * 1024)) {
      size_t m = (size_t)rl.rlim_cur - (128 * 1024);
      if (m < (size_t)(128 * 1024)) m = (size_t)(128 * 1024);
      rs_main_stack_margin = m;
    } else {
      rs_main_stack_margin = (size_t)(6 * 1024 * 1024);
    }
  }
#endif
  if (rs_track_on) atexit(rs_exit_cleanup);
}

#if defined(__GNUC__)
__attribute__((constructor)) static void rs_env_init_ctor(void) { rs_env_init(); }
#endif

static size_t rs_alloc_count = 0;
static size_t rs_alloc_bytes = 0;

static void *rs_xmalloc(size_t n) {
  void *p;
  size_t want = n ? n : 1;
  if (rs_live_bytes + want > rs_mem_limit) rs_throw_nomem("memory limit exceeded");
  p = malloc(want);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  rs_alloc_count++;
  rs_alloc_bytes += n;
  rs_live_bytes += want;
  rs_live_blocks++;
  if (rs_track_on) rs_track_add(p, want);
  return p;
}

static void *rs_xrealloc(void *ptr, size_t n) {
  void *p;
  size_t want = n ? n : 1;
  size_t old_sz = 0;
  int had = 0;
  if (rs_track_on && ptr) had = rs_track_del(ptr, &old_sz);
  if (rs_live_bytes + want > rs_mem_limit && (!had || rs_live_bytes + want - old_sz > rs_mem_limit))
    rs_throw_nomem("memory limit exceeded");
  p = realloc(ptr, want);
  if (!p) {
    if (had) rs_track_add(ptr, old_sz);
    fputs("out of memory\n", stderr);
    exit(1);
  }
  if (had) rs_live_bytes -= old_sz;
  rs_live_bytes += want;
  if (rs_track_on) rs_track_add(p, want);
  return p;
}

static void rs_free(void *p) {
  size_t sz = 0;
  if (!p) return;
  if (!rs_track_on) { free(p); return; }
  if (!rs_track_del(p, &sz)) rs_throw_nomem("invalid free");
  if (rs_live_bytes >= sz) rs_live_bytes -= sz; else rs_live_bytes = 0;
  if (rs_live_blocks > 0) rs_live_blocks--;
  free(p);
}

static char *rs_strdup_len(const char *s, size_t n) {
  char *copy = rs_xmalloc(n + 1);
  memcpy(copy, s, n);
  copy[n] = '\0';
  return copy;
}

static char *rs_strdup(const char *s) { return rs_strdup_len(s, strlen(s)); }

static void buf_init(RsBuf *b) { memset(b, 0, sizeof(*b)); }

static void buf_reserve(RsBuf *b, size_t extra) {
  if (b->len + extra + 1 > b->cap) {
    size_t next = b->cap ? b->cap * 2 : 64;
    while (next < b->len + extra + 1) next *= 2;
    b->data = rs_xrealloc(b->data, next);
    b->cap = next;
  }
}

static void buf_putc(RsBuf *b, char c) {
  buf_reserve(b, 1);
  b->data[b->len++] = c;
  b->data[b->len] = '\0';
}

static void buf_write(RsBuf *b, const char *s, size_t n) {
  buf_reserve(b, n);
  memcpy(b->data + b->len, s, n);
  b->len += n;
  b->data[b->len] = '\0';
}

static void buf_puts(RsBuf *b, const char *s) { buf_write(b, s, strlen(s)); }

static void buf_printf(RsBuf *b, const char *fmt, ...) {
  char tmp[128];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(tmp, sizeof(tmp), fmt, ap);
  va_end(ap);
  buf_puts(b, tmp);
}

static RsValue rs_make(RsTag tag) {
  RsValue v;
  memset(&v, 0, sizeof(v));
  v.tag = tag;
  return v;
}

static RsValue rs_nil(void) { return rs_make(RS_NIL); }
static RsValue rs_int(int64_t n) { RsValue v = rs_make(RS_INT); v.i = n; return v; }
static RsValue rs_float(double d) { RsValue v = rs_make(RS_FLOAT); v.f = d; return v; }
static RsValue rs_bool(int b) { RsValue v = rs_make(RS_BOOL); v.b = b ? 1 : 0; return v; }

static RsValue rs_strn(const char *s, size_t n) {
  RsValue v = rs_make(RS_STR);
  v.s = rs_strdup_len(s, n);
  v.slen = n;
  return v;
}

static RsValue rs_str(const char *s) { return rs_strn(s, strlen(s)); }

static RsValue rs_sym(const char *s) {
  RsValue v = rs_str(s);
  v.tag = RS_SYM;
  return v;
}

static RsList *rs_list_new(void) {
  RsList *list = rs_xmalloc(sizeof(RsList));
  memset(list, 0, sizeof(*list));
  return list;
}

static void rs_list_push(RsList *list, RsValue v) {
  if (list->len >= list->cap) {
    list->cap = list->cap ? list->cap * 2 : 8;
    list->items = rs_xrealloc(list->items, sizeof(RsValue) * list->cap);
  }
  list->items[list->len++] = v;
}

static RsValue rs_list_val(RsList *list) {
  RsValue v = rs_make(RS_LIST);
  v.list = list;
  return v;
}

static RsDict *rs_dict_new(void) {
  RsDict *dict = rs_xmalloc(sizeof(RsDict));
  memset(dict, 0, sizeof(*dict));
  return dict;
}

static int rs_truthy(RsValue v);

static int rs_equal(RsValue a, RsValue b);

static int rs_dict_find(RsDict *dict, RsValue key) {
  size_t i;
  for (i = 0; i < dict->len; i++) {
    if (rs_equal(dict->items[i].key, key)) return (int)i;
  }
  return -1;
}

static void rs_dict_set(RsDict *dict, RsValue key, RsValue val) {
  int idx = rs_dict_find(dict, key);
  if (idx >= 0) { dict->items[idx].val = val; return; }
  if (dict->len >= dict->cap) {
    dict->cap = dict->cap ? dict->cap * 2 : 8;
    dict->items = rs_xrealloc(dict->items, sizeof(RsPair) * dict->cap);
  }
  dict->items[dict->len].key = key;
  dict->items[dict->len].val = val;
  dict->len++;
}

static int rs_dict_get(RsDict *dict, RsValue key, RsValue *out) {
  int idx = rs_dict_find(dict, key);
  if (idx < 0) return 0;
  *out = dict->items[idx].val;
  return 1;
}

static RsValue rs_dict_val(RsDict *dict) {
  RsValue v = rs_make(RS_DICT);
  v.dict = dict;
  return v;
}

static RsCell *rs_cell_new(RsValue v) {
  RsCell *cell = rs_xmalloc(sizeof(RsCell));
  cell->value = v;
  return cell;
}

static RsValue rs_cell_value(RsCell *cell) {
  RsValue v = rs_make(RS_CELL);
  v.cell = cell;
  return v;
}

static RsValue rs_deref(RsValue v) {
  if (v.tag == RS_CELL) return v.cell->value;
  return v;
}

static const char *rs_type_name(RsValue v) {
  switch (v.tag) {
    case RS_INT: return "Int";
    case RS_FLOAT: return "Float";
    case RS_BOOL: return "Bool";
    case RS_STR: return "String";
    case RS_SYM: return "Symbol";
    case RS_LIST: return "List";
    case RS_DICT: return "Dict";
    case RS_FUNC: return "Function";
    case RS_CELL: return "Cell";
    case RS_OBJECT: return "Object";
    default: return "Nil";
  }
}

static void format_double(RsBuf *b, double d) {
  char tmp[64];
  char digits[32];
  int exp10 = 0;
  int prec;
  int di = 0;
  int neg = 0;
  const char *q;
  if (isnan(d)) { buf_puts(b, "NaN"); return; }
  if (isinf(d)) { buf_puts(b, d > 0 ? "Infinity" : "-Infinity"); return; }
  tmp[0] = '\0';
  for (prec = 1; prec <= 17; prec++) {
    char candidate[64];
    snprintf(candidate, sizeof(candidate), "%.*e", prec - 1, d);
    strcpy(tmp, candidate);
    if (strtod(candidate, NULL) == d) break;
  }
  q = tmp;
  if (*q == '-') { neg = 1; q++; }
  while (*q && *q != 'e' && *q != 'E') {
    if (*q != '.') digits[di++] = *q;
    q++;
  }
  digits[di] = '\0';
  if (*q == 'e' || *q == 'E') exp10 = atoi(q + 1);
  while (di > 1 && digits[di - 1] == '0') digits[--di] = '\0';
  if (neg) buf_putc(b, '-');
  if (d != 0.0 && (exp10 < -1 || exp10 >= 7)) {
    buf_putc(b, digits[0]);
    buf_putc(b, '.');
    if (di > 1) buf_puts(b, digits + 1);
    else buf_putc(b, '0');
    buf_putc(b, 'e');
    {
      char eb[16];
      snprintf(eb, sizeof(eb), "%d", exp10);
      buf_puts(b, eb);
    }
    return;
  }
  if (exp10 >= 0) {
    int i;
    for (i = 0; i <= exp10; i++) buf_putc(b, i < di ? digits[i] : '0');
    buf_putc(b, '.');
    if (di > exp10 + 1) buf_puts(b, digits + exp10 + 1);
    else buf_putc(b, '0');
    return;
  }
  buf_puts(b, "0.");
  {
    int i;
    for (i = 0; i < -exp10 - 1; i++) buf_putc(b, '0');
  }
  buf_puts(b, digits);
}

static void append_display(RsBuf *b, RsValue v, int inspect);
static void append_inspect(RsBuf *b, RsValue v) { append_display(b, v, 1); }

static void append_escaped(RsBuf *b, const char *s, size_t n) {
  size_t i;
  buf_putc(b, '"');
  for (i = 0; i < n; i++) {
    unsigned char c = (unsigned char)s[i];
    if (c == '"') buf_puts(b, "\\\"");
    else if (c == '\\') buf_puts(b, "\\\\");
    else if (c == '\n') buf_puts(b, "\\n");
    else if (c == '\t') buf_puts(b, "\\t");
    else if (c == '\r') buf_puts(b, "\\r");
    else if (c < 32) buf_printf(b, "\\u%04x", c);
    else buf_putc(b, (char)c);
  }
  buf_putc(b, '"');
}

static const char *rs_class_name(RsValue klass);

static void append_display(RsBuf *b, RsValue v, int inspect) {
  size_t i;
  switch (v.tag) {
    case RS_NIL: buf_puts(b, "nil"); return;
    case RS_INT: buf_printf(b, "%lld", (long long)v.i); return;
    case RS_FLOAT: format_double(b, v.f); return;
    case RS_BOOL: buf_puts(b, v.b ? "true" : "false"); return;
    case RS_STR:
      if (inspect) append_escaped(b, v.s, v.slen);
      else buf_write(b, v.s, v.slen);
      return;
    case RS_SYM:
      if (inspect) buf_putc(b, ':');
      buf_write(b, v.s, v.slen);
      return;
    case RS_LIST:
      buf_putc(b, '[');
      for (i = 0; i < v.list->len; i++) {
        if (i) buf_puts(b, ", ");
        append_inspect(b, v.list->items[i]);
      }
      buf_putc(b, ']');
      return;
    case RS_DICT:
      buf_putc(b, '{');
      for (i = 0; i < v.dict->len; i++) {
        if (i) buf_puts(b, ", ");
        append_inspect(b, v.dict->items[i].key);
        buf_puts(b, "=>");
        append_inspect(b, v.dict->items[i].val);
      }
      buf_putc(b, '}');
      return;
    case RS_FUNC:
      if (v.fn->code >= 0) buf_printf(b, "<func %d>", v.fn->code);
      else buf_printf(b, "<builtin %s>", "builtin");
      return;
    case RS_CELL: buf_puts(b, "<cell>"); return;
    case RS_OBJECT:
      buf_putc(b, '<');
      buf_puts(b, rs_class_name(v.obj->klass));
      buf_puts(b, " object>");
      return;
  }
}

static char *rs_to_cstr(RsValue v, int inspect) {
  RsBuf b;
  buf_init(&b);
  append_display(&b, v, inspect);
  if (!b.data) return rs_strdup("");
  return b.data;
}

static int rs_truthy(RsValue v) {
  return !(v.tag == RS_NIL || (v.tag == RS_BOOL && !v.b));
}

static int rs_is_number(RsValue v) { return v.tag == RS_INT || v.tag == RS_FLOAT; }

static double rs_as_double(RsValue v) {
  if (v.tag == RS_INT) return (double)v.i;
  return v.f;
}

static int rs_equal(RsValue a, RsValue b) {
  size_t i;
  a = rs_deref(a);
  b = rs_deref(b);
  if (rs_is_number(a) && rs_is_number(b)) return rs_as_double(a) == rs_as_double(b);
  if (a.tag != b.tag) {
    if ((a.tag == RS_STR && b.tag == RS_SYM) || (a.tag == RS_SYM && b.tag == RS_STR))
      return a.slen == b.slen && memcmp(a.s, b.s, a.slen) == 0;
    return 0;
  }
  switch (a.tag) {
    case RS_NIL: return 1;
    case RS_INT: return a.i == b.i;
    case RS_FLOAT: return a.f == b.f;
    case RS_BOOL: return a.b == b.b;
    case RS_STR: case RS_SYM: return a.slen == b.slen && memcmp(a.s, b.s, a.slen) == 0;
    case RS_LIST:
      if (a.list->len != b.list->len) return 0;
      for (i = 0; i < a.list->len; i++) if (!rs_equal(a.list->items[i], b.list->items[i])) return 0;
      return 1;
    case RS_DICT:
      if (a.dict->len != b.dict->len) return 0;
      for (i = 0; i < a.dict->len; i++) {
        RsValue found;
        if (!rs_dict_get(b.dict, a.dict->items[i].key, &found)) return 0;
        if (!rs_equal(a.dict->items[i].val, found)) return 0;
      }
      return 1;
    case RS_FUNC: return a.fn == b.fn;
    case RS_CELL: return a.cell == b.cell;
    case RS_OBJECT: return a.obj == b.obj;
  }
  return 0;
}

static int rs_compare(RsValue a, RsValue b) {
  a = rs_deref(a);
  b = rs_deref(b);
  if (rs_is_number(a) && rs_is_number(b)) {
    double x = rs_as_double(a), y = rs_as_double(b);
    return x < y ? -1 : (x > y ? 1 : 0);
  }
  if ((a.tag == RS_STR || a.tag == RS_SYM) && (b.tag == RS_STR || b.tag == RS_SYM)) {
    size_t n = a.slen < b.slen ? a.slen : b.slen;
    int c = memcmp(a.s, b.s, n);
    if (c) return c < 0 ? -1 : 1;
    return a.slen < b.slen ? -1 : (a.slen > b.slen ? 1 : 0);
  }
  if (a.tag == RS_BOOL && b.tag == RS_BOOL) return a.b < b.b ? -1 : (a.b > b.b ? 1 : 0);
  if (a.tag == RS_LIST && b.tag == RS_LIST) {
    size_t n = a.list->len < b.list->len ? a.list->len : b.list->len;
    size_t i;
    for (i = 0; i < n; i++) {
      int c = rs_compare(a.list->items[i], b.list->items[i]);
      if (c) return c;
    }
    return a.list->len < b.list->len ? -1 : (a.list->len > b.list->len ? 1 : 0);
  }
  const char *ta = rs_type_name(a);
  const char *tb = rs_type_name(b);
  int c = strcmp(ta, tb);
  return c < 0 ? -1 : (c > 0 ? 1 : 0);
}

static const char *rs_class_name(RsValue klass) {
  RsValue name;
  if (klass.tag == RS_DICT) {
    if (rs_dict_get(klass.dict, rs_sym("__name"), &name)) {
      if (name.tag == RS_STR || name.tag == RS_SYM) return name.s;
    }
  }
  if (klass.tag == RS_OBJECT) return rs_class_name(klass.obj->klass);
  return "Object";
}

typedef struct RsFrame RsFrame;
struct RsFrame {
  jmp_buf buf;
  RsFrame *prev;
};

#if defined(_MSC_VER) || (defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L)
static _Thread_local RsFrame *rs_top_frame = NULL;
static _Thread_local RsValue rs_pending_error;
#else
static RsFrame *rs_top_frame = NULL;
static RsValue rs_pending_error;
#endif

static void rs_throw_value(RsValue v) {
  rs_pending_error = v;
  if (rs_top_frame) longjmp(rs_top_frame->buf, 1);
  char *text = rs_to_cstr(v, 0);
  fprintf(stderr, "error: %s\n", text);
  exit(1);
}

static void rs_throw(const char *message) { rs_throw_value(rs_str(message)); }

static void rs_throw_nomem(const char *msg) {
  RsValue v;
  memset(&v, 0, sizeof(v));
  v.tag = RS_STR;
  v.s = (char *)msg;
  v.slen = strlen(msg);
  rs_pending_error = v;
  if (rs_top_frame) longjmp(rs_top_frame->buf, 1);
  fprintf(stderr, "error: %s\n", msg);
  exit(1);
}

static void rs_type_error(const char *what, RsValue a, RsValue b) {
  RsBuf buf;
  buf_init(&buf);
  buf_puts(&buf, "undefined ");
  buf_puts(&buf, what);
  buf_puts(&buf, " for ");
  buf_puts(&buf, rs_type_name(a));
  buf_puts(&buf, " and ");
  buf_puts(&buf, rs_type_name(b));
  rs_throw_value(rs_str(buf.data ? buf.data : "type error"));
}

static RsValue rs_call(RsValue callee, int nargs, RsValue *args);
static RsValue rs_method(RsValue recv, const char *name, int nargs, RsValue *args);
static RsValue rs_builtin_dispatch(int id, int nargs, RsValue *args);
static const char *rs_builtin_names[];

static int rs_builtin_id(const char *name) {
  int i;
  for (i = 0; rs_builtin_names[i]; i++) {
    if (strcmp(rs_builtin_names[i], name) == 0) return i;
  }
  return -1;
}

static RsClosure *rs_closure_new(int code, int builtin, RsValue *caps, size_t ncaps, RsValue *bound, size_t nbound) {
  RsClosure *fn = rs_xmalloc(sizeof(RsClosure));
  memset(fn, 0, sizeof(*fn));
  fn->code = code;
  fn->builtin = builtin;
  fn->ncaps = ncaps;
  fn->nbound = nbound;
  if (ncaps) {
    fn->caps = rs_xmalloc(sizeof(RsValue) * ncaps);
    memcpy(fn->caps, caps, sizeof(RsValue) * ncaps);
  }
  if (nbound) {
    fn->bound = rs_xmalloc(sizeof(RsValue) * nbound);
    memcpy(fn->bound, bound, sizeof(RsValue) * nbound);
  }
  return fn;
}

static RsValue rs_make_func(int code, RsValue *caps, size_t ncaps) {
  RsValue v = rs_make(RS_FUNC);
  v.fn = rs_closure_new(code, -1, caps, ncaps, NULL, 0);
  return v;
}

static RsValue rs_make_builtin(const char *name) {
  int id = rs_builtin_id(name);
  RsValue v = rs_make(RS_FUNC);
  v.fn = rs_closure_new(-1, id < 0 ? 9999 : id, NULL, 0, NULL, 0);
  return v;
}

static RsValue rs_try_impl(RsValue body_fn, RsValue handler_fn) {
  RsFrame frame;
  RsValue result;
  int saved_depth;
  frame.prev = rs_top_frame;
  saved_depth = rs_call_depth;
  rs_top_frame = &frame;
  if (setjmp(frame.buf) == 0) {
    result = rs_call(body_fn, 0, NULL);
    rs_top_frame = frame.prev;
    return result;
  }
  rs_top_frame = frame.prev;
  rs_call_depth = saved_depth;
  {
    RsValue err = rs_pending_error;
    RsValue hargs[1];
    hargs[0] = err;
    return rs_call(handler_fn, 1, hargs);
  }
}

static int rs_is_ho_partial_name(const char *name) {
  static const char *names[] = {
    "map", "filter", "select", "reject", "reduce", "foldl", "each", "sort_by",
    "group_by", "flat_map", "partition", "zip_with", "any", "all", "min_by",
    "max_by", "each_with_index", NULL
  };
  int i;
  for (i = 0; names[i]; i++) if (strcmp(name, names[i]) == 0) return 1;
  return 0;
}

static RsValue rs_call_impl(RsValue callee, int nargs, RsValue *args) {
  callee = rs_deref(callee);
  if (callee.tag == RS_DICT) {
    RsValue found;
    if (rs_dict_get(callee.dict, rs_sym("__class"), &found) && found.tag == RS_BOOL && found.b)
      return rs_method(callee, "new", nargs, args);
  }
  if (callee.tag != RS_FUNC) {
    RsBuf b;
    buf_init(&b);
    buf_puts(&b, "not callable: ");
    append_display(&b, callee, 1);
    rs_throw_value(rs_str(b.data ? b.data : "not callable"));
    return rs_nil();
  }
  {
    RsClosure *fn = callee.fn;
    size_t total = fn->nbound + (size_t)nargs;
    RsValue *all = NULL;
    size_t i;
    if (total) {
      all = rs_xmalloc(sizeof(RsValue) * total);
      for (i = 0; i < fn->nbound; i++) all[i] = fn->bound[i];
      for (i = 0; i < (size_t)nargs; i++) all[fn->nbound + i] = args[i];
    }
    if (fn->code < 0) {
      const char *name = (fn->builtin >= 0 && fn->builtin < 10000) ? rs_builtin_names[fn->builtin] : "?";
      if (rs_is_ho_partial_name(name) && total == 1) {
        RsValue v = rs_make(RS_FUNC);
        v.fn = rs_closure_new(-1, fn->builtin, fn->caps, fn->ncaps, all, total);
        return v;
      }
      return rs_builtin_dispatch(fn->builtin, (int)total, all);
    }
    {
      int arity = (fn->code >= 0 && fn->code < rs_code_count) ? rs_code_arities[fn->code] : -1;
      if (arity < 0) rs_throw("internal: bad function id");
      if ((int)total < arity) {
        RsValue v = rs_make(RS_FUNC);
        v.fn = rs_closure_new(fn->code, -1, fn->caps, fn->ncaps, all, total);
        return v;
      }
      if ((int)total > arity) rs_throw("wrong number of arguments");
      return rs_code_table[fn->code](all, (int)total, fn);
    }
  }
}

static RsValue rs_call(RsValue callee, int nargs, RsValue *args) {
  RsValue r;
  char probe;
  char *base;
  intptr_t d;
  if (++rs_call_depth > rs_max_depth) {
    rs_call_depth--;
    rs_throw_nomem("recursion depth exceeded");
  }
  base = rs_stack_base_get(&probe);
  if (base) {
    d = (intptr_t)base - (intptr_t)&probe;
    if (d > (intptr_t)rs_stack_margin_get()) {
      rs_call_depth--;
      rs_throw_nomem("recursion depth exceeded");
    }
  }
  r = rs_call_impl(callee, nargs, args);
  rs_call_depth--;
  return r;
}

static int64_t rs_wrap_mul(int64_t a, int64_t b) {
  return (int64_t)((uint64_t)a * (uint64_t)b);
}

static double rs_num_to_double(RsValue v, const char *what) {
  if (v.tag == RS_INT) return (double)v.i;
  if (v.tag == RS_FLOAT) return v.f;
  RsBuf b;
  buf_init(&b);
  buf_puts(&b, "expected number, got ");
  buf_puts(&b, rs_type_name(v));
  (void)what;
  rs_throw_value(rs_str(b.data ? b.data : "expected number"));
  return 0;
}

static int64_t rs_to_int64(RsValue v) {
  char *end = NULL;
  if (v.tag == RS_INT) return v.i;
  if (v.tag == RS_FLOAT) {
    if (isnan(v.f) || isinf(v.f)) rs_throw("cannot convert NaN or Infinity to Int");
    return (int64_t)nearbyint(v.f);
  }
  if (v.tag == RS_BOOL) return v.b ? 1 : 0;
  if (v.tag == RS_STR || v.tag == RS_SYM) {
    if (v.slen == 0) return 0;
    return (int64_t)strtoll(v.s, &end, 10);
  }
  if (v.tag == RS_NIL) return 0;
  rs_throw("cannot convert to Int");
  return 0;
}

static double rs_to_double_value(RsValue v) {
  if (v.tag == RS_INT) return (double)v.i;
  if (v.tag == RS_FLOAT) return v.f;
  if (v.tag == RS_STR || v.tag == RS_SYM) return strtod(v.s, NULL);
  if (v.tag == RS_NIL) return 0;
  rs_throw("cannot convert to Float");
  return 0;
}

static RsValue rs_add(RsValue a, RsValue b) {
  a = rs_deref(a); b = rs_deref(b);
  if (a.tag == RS_STR && b.tag == RS_STR) {
    RsValue v = rs_make(RS_STR);
    v.slen = a.slen + b.slen;
    v.s = rs_xmalloc(v.slen + 1);
    memcpy(v.s, a.s, a.slen);
    memcpy(v.s + a.slen, b.s, b.slen);
    v.s[v.slen] = '\0';
    return v;
  }
  if (a.tag == RS_LIST && b.tag == RS_LIST) {
    RsList *list = rs_list_new();
    size_t i;
    for (i = 0; i < a.list->len; i++) rs_list_push(list, a.list->items[i]);
    for (i = 0; i < b.list->len; i++) rs_list_push(list, b.list->items[i]);
    return rs_list_val(list);
  }
  if (a.tag == RS_INT && b.tag == RS_INT) return rs_int((int64_t)((uint64_t)a.i + (uint64_t)b.i));
  if (rs_is_number(a) && rs_is_number(b)) return rs_float(rs_as_double(a) + rs_as_double(b));
  if (a.tag == RS_STR) {
    char *bs = rs_to_cstr(b, 0);
    RsValue v = rs_strn(a.s, a.slen);
    size_t bl = strlen(bs);
    v.s = rs_xrealloc(v.s, a.slen + bl + 1);
    memcpy(v.s + a.slen, bs, bl + 1);
    v.slen += bl;
    return v;
  }
  if (b.tag == RS_STR) {
    char *as = rs_to_cstr(a, 0);
    size_t al = strlen(as);
    RsValue v = rs_make(RS_STR);
    v.slen = al + b.slen;
    v.s = rs_xmalloc(v.slen + 1);
    memcpy(v.s, as, al);
    memcpy(v.s + al, b.s, b.slen);
    v.s[v.slen] = '\0';
    return v;
  }
  rs_type_error("+", a, b);
  return rs_nil();
}

static RsValue rs_arith(const char *op, RsValue a, RsValue b) {
  a = rs_deref(a); b = rs_deref(b);
  if (a.tag == RS_INT && b.tag == RS_INT) {
    uint64_t x = (uint64_t)a.i, y = (uint64_t)b.i;
    if (strcmp(op, "-") == 0) return rs_int((int64_t)(x - y));
    if (strcmp(op, "*") == 0) return rs_int((int64_t)(x * y));
    if (strcmp(op, "/") == 0) {
      if (b.i == 0) rs_throw("division by zero");
      if (a.i == INT64_MIN && b.i == -1) return rs_int(INT64_MIN);
      {
        int64_t q = a.i / b.i;
        int64_t r = a.i % b.i;
        if (r != 0 && ((r < 0) != (b.i < 0))) q -= 1;
        return rs_int(q);
      }
    }
    if (strcmp(op, "%") == 0) {
      if (b.i == 0) rs_throw("division by zero");
      if (a.i == INT64_MIN && b.i == -1) return rs_int(0);
      int64_t r = a.i % b.i;
      if (r != 0 && ((r < 0) != (b.i < 0))) r += b.i;
      return rs_int(r);
    }
  }
  if (rs_is_number(a) && rs_is_number(b)) {
    double x = rs_as_double(a), y = rs_as_double(b);
    if (strcmp(op, "-") == 0) return rs_float(x - y);
    if (strcmp(op, "*") == 0) return rs_float(x * y);
    if (strcmp(op, "/") == 0) return rs_float(x / y);
    if (strcmp(op, "%") == 0) return rs_float(x - y * (double)(int64_t)(x / y));
  }
  rs_type_error(op, a, b);
  return rs_nil();
}

static RsValue rs_pow(RsValue a, RsValue b) {
  a = rs_deref(a); b = rs_deref(b);
  if (a.tag == RS_INT && b.tag == RS_INT && b.i >= 0) {
    uint64_t result = 1, base = (uint64_t)a.i;
    int64_t e = b.i;
    while (e > 0) {
      if (e & 1) result *= base;
      base *= base;
      e >>= 1;
    }
    return rs_int((int64_t)result);
  }
  return rs_float(pow(rs_num_to_double(a, "**"), rs_num_to_double(b, "**")));
}

static void rs_flatten_into(RsList *out, RsValue v) {
  v = rs_deref(v);
  if (v.tag == RS_LIST) {
    size_t k;
    for (k = 0; k < v.list->len; k++) rs_flatten_into(out, v.list->items[k]);
  } else {
    rs_list_push(out, v);
  }
}

static RsValue rs_concat(RsValue a, RsValue b) {
  a = rs_deref(a); b = rs_deref(b);
  if (a.tag == RS_INT && b.tag == RS_INT) {
    int shift = b.i < 0 ? 0 : (b.i > 62 ? 62 : (int)b.i);
    return rs_int((int64_t)((uint64_t)a.i << shift));
  }
  if (a.tag == RS_STR && b.tag == RS_STR) return rs_add(a, b);
  if (a.tag == RS_LIST && b.tag == RS_LIST) return rs_add(a, b);
  if (a.tag == RS_LIST) {
    RsList *list = rs_list_new();
    size_t i;
    for (i = 0; i < a.list->len; i++) rs_list_push(list, a.list->items[i]);
    rs_list_push(list, b);
    return rs_list_val(list);
  }
  rs_type_error("++", a, b);
  return rs_nil();
}

static RsValue rs_cons(RsValue head, RsValue tail) {
  head = rs_deref(head); tail = rs_deref(tail);
  if (tail.tag == RS_LIST) {
    RsList *list = rs_list_new();
    size_t i;
    rs_list_push(list, head);
    for (i = 0; i < tail.list->len; i++) rs_list_push(list, tail.list->items[i]);
    return rs_list_val(list);
  }
  if (tail.tag == RS_STR) {
    char *hs = rs_to_cstr(head, 0);
    size_t hl = strlen(hs);
    RsValue v = rs_make(RS_STR);
    v.slen = hl + tail.slen;
    v.s = rs_xmalloc(v.slen + 1);
    memcpy(v.s, hs, hl);
    memcpy(v.s + hl, tail.s, tail.slen);
    v.s[v.slen] = '\0';
    return v;
  }
  rs_type_error(":", head, tail);
  return rs_nil();
}

static RsValue rs_index(RsValue cont, RsValue idx) {
  cont = rs_deref(cont); idx = rs_deref(idx);
  if (cont.tag == RS_LIST) {
    int64_t i = rs_to_int64(idx);
    int64_t n = (int64_t)cont.list->len;
    if (i < 0) i += n;
    if (i < 0 || i >= n) rs_throw("list index out of bounds");
    return cont.list->items[i];
  }
  if (cont.tag == RS_STR) {
    int64_t i = rs_to_int64(idx);
    int64_t n = (int64_t)cont.slen;
    if (i < 0) i += n;
    if (i < 0 || i >= n) rs_throw("string index out of bounds");
    return rs_strn(cont.s + i, 1);
  }
  if (cont.tag == RS_DICT) {
    RsValue found;
    if (rs_dict_get(cont.dict, idx, &found)) return found;
    return rs_nil();
  }
  rs_throw("cannot index this value");
  return rs_nil();
}

static RsValue rs_store_index(RsValue cont, RsValue idx, RsValue v) {
  cont = rs_deref(cont); idx = rs_deref(idx); v = rs_deref(v);
  if (cont.tag == RS_LIST) {
    int64_t i = rs_to_int64(idx);
    int64_t n = (int64_t)cont.list->len;
    RsList *list = rs_list_new();
    int64_t j;
    if (i < 0) i += n;
    if (i < 0 || i >= n) rs_throw("list index out of bounds");
    for (j = 0; j < n; j++) rs_list_push(list, j == i ? v : cont.list->items[j]);
    return rs_list_val(list);
  }
  if (cont.tag == RS_DICT) {
    rs_dict_set(cont.dict, idx, v);
    return cont;
  }
  rs_throw("cannot store index into this value");
  return rs_nil();
}

static RsValue rs_range(int inclusive, RsValue lo_v, RsValue hi_v) {
  int64_t lo = rs_to_int64(lo_v);
  int64_t hi = rs_to_int64(hi_v);
  int64_t end = inclusive ? hi : hi - 1;
  RsList *list = rs_list_new();
  int64_t i;
  for (i = lo; i <= end; i++) {
    rs_list_push(list, rs_int(i));
    if (i == INT64_MAX) break;
  }
  return rs_list_val(list);
}

static RsValue rs_head(RsValue v) {
  v = rs_deref(v);
  if (v.tag == RS_LIST) {
    if (v.list->len == 0) rs_throw("head of empty list");
    return v.list->items[0];
  }
  if (v.tag == RS_STR) {
    if (v.slen == 0) rs_throw("head of empty string");
    return rs_strn(v.s, 1);
  }
  rs_throw("head of non-list");
  return rs_nil();
}

static RsValue rs_tail(RsValue v) {
  v = rs_deref(v);
  if (v.tag == RS_LIST) {
    RsList *list = rs_list_new();
    size_t i;
    if (v.list->len == 0) rs_throw("tail of empty list");
    for (i = 1; i < v.list->len; i++) rs_list_push(list, v.list->items[i]);
    return rs_list_val(list);
  }
  if (v.tag == RS_STR) {
    if (v.slen == 0) rs_throw("tail of empty string");
    return rs_strn(v.s + 1, v.slen - 1);
  }
  rs_throw("tail of non-list");
  return rs_nil();
}

static int64_t rs_length(RsValue v) {
  v = rs_deref(v);
  if (v.tag == RS_LIST) return (int64_t)v.list->len;
  if (v.tag == RS_STR || v.tag == RS_SYM) return (int64_t)v.slen;
  if (v.tag == RS_DICT) return (int64_t)v.dict->len;
  rs_throw("no length for this value");
  return 0;
}

static void marshal_put(RsBuf *b, RsValue v, int depth) {
  size_t i;
  if (depth > 512) rs_throw("marshal: value too deep");
  switch (v.tag) {
    case RS_INT:
      buf_putc(b, 0);
      { uint64_t u = (uint64_t)v.i; int k; for (k = 0; k < 8; k++) buf_putc(b, (char)((u >> (8 * k)) & 255)); }
      return;
    case RS_FLOAT: {
      uint64_t u;
      int k;
      memcpy(&u, &v.f, sizeof(u));
      buf_putc(b, 1);
      for (k = 0; k < 8; k++) buf_putc(b, (char)((u >> (8 * k)) & 255));
      return;
    }
    case RS_BOOL: buf_putc(b, 2); buf_putc(b, v.b ? 1 : 0); return;
    case RS_STR: case RS_SYM: {
      uint32_t n = (uint32_t)v.slen;
      int k;
      buf_putc(b, v.tag == RS_STR ? 3 : 4);
      for (k = 0; k < 4; k++) buf_putc(b, (char)((n >> (8 * k)) & 255));
      buf_write(b, v.s, v.slen);
      return;
    }
    case RS_LIST:
      buf_putc(b, 5);
      { uint32_t n = (uint32_t)v.list->len; int k; for (k = 0; k < 4; k++) buf_putc(b, (char)((n >> (8 * k)) & 255)); }
      for (i = 0; i < v.list->len; i++) marshal_put(b, v.list->items[i], depth + 1);
      return;
    case RS_DICT:
      buf_putc(b, 6);
      { uint32_t n = (uint32_t)v.dict->len; int k; for (k = 0; k < 4; k++) buf_putc(b, (char)((n >> (8 * k)) & 255)); }
      for (i = 0; i < v.dict->len; i++) {
        marshal_put(b, v.dict->items[i].key, depth + 1);
        marshal_put(b, v.dict->items[i].val, depth + 1);
      }
      return;
    case RS_FUNC: {
      int k;
      buf_putc(b, 7);
      { uint32_t u = (uint32_t)v.fn->code; for (k = 0; k < 4; k++) buf_putc(b, (char)((u >> (8 * k)) & 255)); }
      { uint32_t u = (uint32_t)v.fn->builtin; for (k = 0; k < 4; k++) buf_putc(b, (char)((u >> (8 * k)) & 255)); }
      { uint32_t n = (uint32_t)v.fn->ncaps; for (k = 0; k < 4; k++) buf_putc(b, (char)((n >> (8 * k)) & 255)); }
      for (i = 0; i < v.fn->ncaps; i++) marshal_put(b, v.fn->caps[i], depth + 1);
      { uint32_t n = (uint32_t)v.fn->nbound; for (k = 0; k < 4; k++) buf_putc(b, (char)((n >> (8 * k)) & 255)); }
      for (i = 0; i < v.fn->nbound; i++) marshal_put(b, v.fn->bound[i], depth + 1);
      return;
    }
    case RS_NIL: buf_putc(b, 12); return;
    default: rs_throw("objects and refs are not serializable");
  }
}

typedef struct {
  const uint8_t *data;
  size_t len;
  size_t pos;
} RsCursor;

static uint8_t cursor_byte(RsCursor *c) {
  if (c->pos >= c->len) rs_throw("unmarshal: truncated input");
  return c->data[c->pos++];
}

static uint32_t cursor_u32(RsCursor *c) {
  uint32_t v = 0;
  int k;
  for (k = 0; k < 4; k++) v |= (uint32_t)cursor_byte(c) << (8 * k);
  return v;
}

static uint64_t cursor_u64(RsCursor *c) {
  uint64_t v = 0;
  int k;
  for (k = 0; k < 8; k++) v |= (uint64_t)cursor_byte(c) << (8 * k);
  return v;
}

static RsValue unmarshal_get(RsCursor *c, int depth) {
  uint8_t tag;
  size_t i;
  if (depth > 512) rs_throw("unmarshal: value too deep");
  tag = cursor_byte(c);
  switch (tag) {
    case 0: return rs_int((int64_t)cursor_u64(c));
    case 1: { uint64_t u = cursor_u64(c); double d; memcpy(&d, &u, sizeof(d)); return rs_float(d); }
    case 2: return rs_bool(cursor_byte(c) != 0);
    case 3: case 4: {
      uint32_t n = cursor_u32(c);
      RsValue v;
      if (c->pos + n > c->len) rs_throw("unmarshal: truncated string");
      v = rs_make(tag == 3 ? RS_STR : RS_SYM);
      v.s = rs_strdup_len((const char *)(c->data + c->pos), n);
      v.slen = n;
      c->pos += n;
      return v;
    }
    case 5: {
      uint32_t n = cursor_u32(c);
      RsList *list = rs_list_new();
      for (i = 0; i < n; i++) rs_list_push(list, unmarshal_get(c, depth + 1));
      return rs_list_val(list);
    }
    case 6: {
      uint32_t n = cursor_u32(c);
      RsDict *dict = rs_dict_new();
      for (i = 0; i < n; i++) {
        RsValue k = unmarshal_get(c, depth + 1);
        RsValue val = unmarshal_get(c, depth + 1);
        rs_dict_set(dict, k, val);
      }
      return rs_dict_val(dict);
    }
    case 7: case 8: {
      int code, builtin;
      uint32_t ncode = cursor_u32(c);
      uint32_t nbuiltin = cursor_u32(c);
      uint32_t ncaps = cursor_u32(c);
      RsValue *caps = NULL;
      RsValue *bound = NULL;
      RsValue v = rs_make(RS_FUNC);
      if (ncaps) caps = rs_xmalloc(sizeof(RsValue) * ncaps);
      for (i = 0; i < ncaps; i++) caps[i] = unmarshal_get(c, depth + 1);
      {
        uint32_t nbound = cursor_u32(c);
        if (nbound) bound = rs_xmalloc(sizeof(RsValue) * nbound);
        for (i = 0; i < nbound; i++) bound[i] = unmarshal_get(c, depth + 1);
        code = (int)ncode;
        builtin = (int)nbuiltin;
        v.fn = rs_closure_new(code, builtin, caps, ncaps, bound, nbound);
      }
      return v;
    }
    case 12: return rs_nil();
    default: rs_throw("unmarshal: unsupported value tag");
  }
  return rs_nil();
}

static int64_t rs_now_ms(void) {
  struct timespec ts;
  timespec_get(&ts, TIME_UTC);
  return (int64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000;
}

static uint64_t rs_rand_state = 88172645463325252ULL;

static uint64_t rs_next_rand(void) {
  rs_rand_state = rs_rand_state * 6364136223846793005ULL + 1442695040888963407ULL;
  return rs_rand_state;
}

#ifdef RS_HAVE_OPENSSL
static int rs_sha256(const unsigned char *data, size_t len, unsigned char out[32]) {
  unsigned int out_len = 0;
  return EVP_Digest(data, len, out, &out_len, EVP_sha256(), NULL) == 1;
}

static int rs_random_bytes(unsigned char *buf, int n) {
  return RAND_bytes(buf, n) == 1;
}
#else
static int rs_sha256(const unsigned char *data, size_t len, unsigned char out[32]) {
  static const uint32_t K[64] = {
    0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,
    0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
    0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,
    0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
    0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,
    0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
    0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,
    0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2
  };
  uint32_t h[8] = {0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19};
  uint64_t bitlen = (uint64_t)len * 8;
  size_t padded = ((len + 9 + 63) / 64) * 64;
  unsigned char *msg = rs_xmalloc(padded);
  size_t i;
  memset(msg, 0, padded);
  memcpy(msg, data, len);
  msg[len] = 0x80;
  for (i = 0; i < 8; i++) msg[padded - 1 - i] = (unsigned char)((bitlen >> (8 * i)) & 255);
  for (size_t base = 0; base < padded; base += 64) {
    uint32_t w[64];
    uint32_t a,b,c,d,e,f,g,hh;
    int t;
    for (t = 0; t < 16; t++) {
      const unsigned char *p = msg + base + (size_t)t * 4;
      w[t] = ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | (uint32_t)p[3];
    }
    for (t = 16; t < 64; t++) {
      uint32_t s0 = ((w[t-15] >> 7) | (w[t-15] << 25)) ^ ((w[t-15] >> 18) | (w[t-15] << 14)) ^ (w[t-15] >> 3);
      uint32_t s1 = ((w[t-2] >> 17) | (w[t-2] << 15)) ^ ((w[t-2] >> 19) | (w[t-2] << 13)) ^ (w[t-2] >> 10);
      w[t] = w[t-16] + s0 + w[t-7] + s1;
    }
    a=h[0]; b=h[1]; c=h[2]; d=h[3]; e=h[4]; f=h[5]; g=h[6]; hh=h[7];
    for (t = 0; t < 64; t++) {
      uint32_t S1 = ((e >> 6) | (e << 26)) ^ ((e >> 11) | (e << 21)) ^ ((e >> 25) | (e << 7));
      uint32_t ch = (e & f) ^ ((~e) & g);
      uint32_t temp1 = hh + S1 + ch + K[t] + w[t];
      uint32_t S0 = ((a >> 2) | (a << 30)) ^ ((a >> 13) | (a << 19)) ^ ((a >> 22) | (a << 10));
      uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
      uint32_t temp2 = S0 + maj;
      hh = g; g = f; f = e; e = d + temp1; d = c; c = b; b = a; a = temp1 + temp2;
    }
    h[0]+=a; h[1]+=b; h[2]+=c; h[3]+=d; h[4]+=e; h[5]+=f; h[6]+=g; h[7]+=hh;
  }
  rs_free(msg);
  for (i = 0; i < 8; i++) {
    out[i*4] = (unsigned char)((h[i] >> 24) & 255);
    out[i*4+1] = (unsigned char)((h[i] >> 16) & 255);
    out[i*4+2] = (unsigned char)((h[i] >> 8) & 255);
    out[i*4+3] = (unsigned char)(h[i] & 255);
  }
  return 1;
}

static int rs_random_bytes(unsigned char *buf, int n) {
  int i;
  for (i = 0; i < n; i++) buf[i] = (unsigned char)(rs_next_rand() >> 33);
  return 1;
}
#endif

#ifdef _WIN32
typedef SOCKET RsSock;
#else
typedef int RsSock;
#endif

static int rs_socket_init(void) {
#ifdef _WIN32
  WSADATA wsa;
  return WSAStartup(MAKEWORD(2, 2), &wsa) == 0;
#else
  return 1;
#endif
}

static RsSock rs_tcp_connect(const char *host, int port) {
  char portbuf[16];
  struct addrinfo hints;
  struct addrinfo *res = NULL;
  struct addrinfo *ai;
  RsSock sock = (RsSock)-1;
  snprintf(portbuf, sizeof(portbuf), "%d", port);
  memset(&hints, 0, sizeof(hints));
  hints.ai_family = AF_UNSPEC;
  hints.ai_socktype = SOCK_STREAM;
  if (getaddrinfo(host, portbuf, &hints, &res) != 0) return (RsSock)-1;
  for (ai = res; ai; ai = ai->ai_next) {
    sock = socket(ai->ai_family, ai->ai_socktype, ai->ai_protocol);
    if (sock == (RsSock)-1) continue;
    if (connect(sock, ai->ai_addr, (int)ai->ai_addrlen) == 0) break;
#ifdef _WIN32
    closesocket(sock);
#else
    close(sock);
#endif
    sock = (RsSock)-1;
  }
  freeaddrinfo(res);
  return sock;
}

static int rs_send_all(RsSock sock, const unsigned char *data, size_t len) {
  size_t sent = 0;
  while (sent < len) {
    int n;
#ifdef _WIN32
    n = send(sock, (const char *)(data + sent), (int)(len - sent), 0);
#else
    n = (int)send(sock, data + sent, len - sent, 0);
#endif
    if (n <= 0) return 0;
    sent += (size_t)n;
  }
  return 1;
}

static int rs_recv_exact(RsSock sock, unsigned char *buf, size_t len) {
  size_t got = 0;
  while (got < len) {
    int n;
#ifdef _WIN32
    n = recv(sock, (char *)(buf + got), (int)(len - got), 0);
#else
    n = (int)recv(sock, buf + got, len - got, 0);
#endif
    if (n <= 0) return 0;
    got += (size_t)n;
  }
  return 1;
}

static void rs_close_sock(RsSock sock) {
#ifdef _WIN32
  closesocket(sock);
#else
  close(sock);
#endif
}

typedef RsValue (*RsDispatchFn)(int nargs, RsValue *args, void *ctx);

typedef struct ThreadJob ThreadJob;
struct ThreadJob {
  RsValue fn;
  RsValue result;
  int done;
#ifdef _WIN32
  HANDLE thread;
  SRWLOCK mu;
  CONDITION_VARIABLE cv;
#else
  pthread_t thread;
  pthread_mutex_t mu;
  pthread_cond_t cv;
#endif
};

static ThreadJob *rs_thread_jobs[1024];
static size_t rs_thread_count = 0;

static void rs_mutex_init_job(ThreadJob *job) {
#ifdef _WIN32
  InitializeSRWLock(&job->mu);
  InitializeConditionVariable(&job->cv);
#else
  pthread_mutex_init(&job->mu, NULL);
  pthread_cond_init(&job->cv, NULL);
#endif
}

static void rs_mutex_lock_job(ThreadJob *job) {
#ifdef _WIN32
  AcquireSRWLockExclusive(&job->mu);
#else
  pthread_mutex_lock(&job->mu);
#endif
}

static void rs_mutex_unlock_job(ThreadJob *job) {
#ifdef _WIN32
  ReleaseSRWLockExclusive(&job->mu);
#else
  pthread_mutex_unlock(&job->mu);
#endif
}

#ifdef _WIN32
static DWORD WINAPI rs_thread_entry(LPVOID arg) {
  ThreadJob *job = (ThreadJob *)arg;
  rs_stack_mark(rs_thread_stack_margin);
  job->result = rs_call(job->fn, 0, NULL);
  rs_mutex_lock_job(job);
  job->done = 1;
  WakeConditionVariable(&job->cv);
  rs_mutex_unlock_job(job);
  return 0;
}
#else
static void *rs_thread_entry(void *arg) {
  ThreadJob *job = (ThreadJob *)arg;
  rs_stack_mark(rs_thread_stack_margin);
  job->result = rs_call(job->fn, 0, NULL);
  rs_mutex_lock_job(job);
  job->done = 1;
  pthread_cond_signal(&job->cv);
  rs_mutex_unlock_job(job);
  return NULL;
}
#endif

typedef struct ChanNode ChanNode;
struct ChanNode {
  RsValue value;
  ChanNode *next;
};

typedef struct {
  ChanNode *head;
  ChanNode *tail;
#ifdef _WIN32
  SRWLOCK mu;
  CONDITION_VARIABLE cv;
#else
  pthread_mutex_t mu;
  pthread_cond_t cv;
#endif
} RsChannel;

static RsChannel *rs_channels[1024];
static size_t rs_channel_count = 0;

static RsChannel *rs_channel_new(void) {
  RsChannel *ch = rs_xmalloc(sizeof(RsChannel));
  memset(ch, 0, sizeof(*ch));
#ifdef _WIN32
  InitializeSRWLock(&ch->mu);
  InitializeConditionVariable(&ch->cv);
#else
  pthread_mutex_init(&ch->mu, NULL);
  pthread_cond_init(&ch->cv, NULL);
#endif
  return ch;
}

static void rs_channel_lock(RsChannel *ch) {
#ifdef _WIN32
  AcquireSRWLockExclusive(&ch->mu);
#else
  pthread_mutex_lock(&ch->mu);
#endif
}

static void rs_channel_unlock(RsChannel *ch) {
#ifdef _WIN32
  ReleaseSRWLockExclusive(&ch->mu);
#else
  pthread_mutex_unlock(&ch->mu);
#endif
}

static void rs_channel_send(RsChannel *ch, RsValue v) {
  ChanNode *node = rs_xmalloc(sizeof(ChanNode));
  node->value = v;
  node->next = NULL;
  rs_channel_lock(ch);
  if (ch->tail) ch->tail->next = node;
  else ch->head = node;
  ch->tail = node;
#ifdef _WIN32
  WakeConditionVariable(&ch->cv);
#else
  pthread_cond_signal(&ch->cv);
#endif
  rs_channel_unlock(ch);
}

static RsValue rs_channel_recv(RsChannel *ch) {
  RsValue v;
  ChanNode *node;
  rs_channel_lock(ch);
  while (!ch->head) {
#ifdef _WIN32
    SleepConditionVariableSRW(&ch->cv, &ch->mu, INFINITE, 0);
#else
    pthread_cond_wait(&ch->cv, &ch->mu);
#endif
  }
  node = ch->head;
  ch->head = node->next;
  if (!ch->head) ch->tail = NULL;
  v = node->value;
  rs_channel_unlock(ch);
  rs_free(node);
  return v;
}

static RsValue rs_remote_eval_impl(const char *host, int port, const char *source) {
  RsSock sock;
  unsigned char lenbuf[4];
  unsigned char rlen[4];
  uint32_t n;
  uint32_t rtotal;
  RsBuf payload;
  RsCursor cursor;
  RsValue result;
  if (!rs_socket_init()) rs_throw("socket init failed");
  sock = rs_tcp_connect(host, port);
  if (sock == (RsSock)-1) rs_throw("cannot connect");
  buf_init(&payload);
  n = (uint32_t)strlen(source);
  lenbuf[0] = (unsigned char)((n >> 24) & 255);
  lenbuf[1] = (unsigned char)((n >> 16) & 255);
  lenbuf[2] = (unsigned char)((n >> 8) & 255);
  lenbuf[3] = (unsigned char)(n & 255);
  rs_send_all(sock, lenbuf, 4);
  rs_send_all(sock, (const unsigned char *)source, n);
  if (!rs_recv_exact(sock, rlen, 4)) rs_throw("remote_eval: no response");
  rtotal = ((uint32_t)rlen[0] << 24) | ((uint32_t)rlen[1] << 16) | ((uint32_t)rlen[2] << 8) | (uint32_t)rlen[3];
  if (rtotal > 64u * 1024u * 1024u) rs_throw("remote_eval: response too large");
  {
    unsigned char *body = rs_xmalloc(rtotal ? rtotal : 1);
    if (!rs_recv_exact(sock, body, rtotal)) rs_throw("remote_eval: truncated response");
    rs_close_sock(sock);
    cursor.data = body;
    cursor.len = rtotal;
    cursor.pos = 0;
    result = unmarshal_get(&cursor, 0);
    return result;
  }
}

static void rs_http_write_all(RsSock sock,
#ifdef RS_HAVE_OPENSSL
                              SSL *ssl,
#endif
                              const unsigned char *data, size_t len) {
  (void)sock;
  (void)data;
  (void)len;
#ifdef RS_HAVE_OPENSSL
  (void)ssl;
#endif
}

static RsValue rs_sqlite_open(const char *path);
static RsValue rs_sqlite_exec(RsValue handle, const char *sql);
static RsValue rs_sqlite_query(RsValue handle, const char *sql);
static void rs_sqlite_close(RsValue handle);

static RsValue rs_http_request(const char *method, const char *url, const char *body, RsDict *headers);

static const char *rs_builtin_names[] = {
  "$write", "puts", "print", "write0",
  "map", "filter", "select", "reject", "reduce", "foldl", "each",
  "head", "first", "tail", "rest", "last", "init", "reverse", "sort",
  "sum", "length", "len", "to_s", "to_i", "to_f", "int", "float", "str",
  "type_of", "type", "class_of", "abs", "min2", "max2", "sqrt", "floor",
  "ceil", "round", "gets", "read_line", "read_all", "rand", "rand_int",
  "srand", "exit", "error", "raise", "now_ms", "time_ms", "sleep_ms",
  "join", "split", "upcase", "downcase", "strip", "env", "zip",
  "flatten", "range_list", "is_nil",
  "replace", "substring", "index_of", "take", "drop", "any", "all",
  "min_list", "max_list", "gcd", "clamp", "merge", "assert", "panic", "try", "ref", "deref", "set_ref",
  "to_a", "dict_from", "entries", "uring_available",
  "http_get", "http_post", "http_request", "sha256", "base64_encode", "base64_decode", "random_bytes",
  "sqlite_open", "sqlite_exec", "sqlite_query", "sqlite_close",
  "step", "each_with_index", "to_h", "min_by", "max_by",
  "spawn", "await", "channel", "send", "recv", "marshal", "unmarshal", "remote_eval",
  "sort_by", "group_by", "chunk", "window", "uniq", "count", "zip_with", "flat_map",
  "partition", "read_file", "write_file", "append_file", "file_exists", "system", "capture",
  "+", "-", "*", "/", "%", "**", "++", "==", "!=", "<", ">", "<=", ">=",
  "read_bytes", "write_bytes", "file_size", "file_delete", "dir_list", "io_read_byte", "io_write_byte", "ord", "chr",
  "region_new", "region_alloc", "region_free", "region_bytes",
  "strbuf_new", "strbuf_push", "strbuf_str", "strbuf_len",
  "arr_new", "arr_push", "arr_get", "arr_set", "arr_len", "arr_pop", "arr_to_list", "arr_from_list",
  "io_open", "io_read", "io_write", "io_close", "io_eof", "io_seek", "io_flush",
  "ffi_lib", "ffi_sym", "ffi_call", "ffi_close",
  "mem_stats", "set_alloc_hook",
  "&", "^", ">>", "bnot", "items", "slice", "sprintf", "int_of_base", "to_s_base",
  "str_reverse", "str_repeat", "str_pad_left", "str_pad_right", "str_trim",
  "str_trim_start", "str_trim_end", "str_count", "str_starts_any", "str_ends_any",
  "str_slice_chars", "str_is_blank", "str_title", "str_camel", "str_snake", "str_kebab",
  "int_abs_diff", "int_sign", "float_floor0", "int_between", "num_round_to",
  "int_log2", "int_pow10", "float_is_nan", "float_is_inf", "int_gcd_list", "int_lcm_list",
  "list_sum_ints", "list_product", "list_min_idx", "list_max_idx", "list_reverse_copy",
  "list_contains_idx", "dict_keys_list", "dict_values_list", "dict_has", "dict_merge3",
  "list_chunk", "list_windows", "list_zip3", "list_flatten1", "list_sort_ints_desc", "list_uniq_by",
  "str_from_bytes", "bytes_from_str", "int_to_digits", "digits_to_int", "str_pad_num",
  NULL
};

static RsValue rs_arg(int nargs, RsValue *args, int idx) {
  if (idx < 0 || idx >= nargs) rs_throw("wrong number of arguments");
  return args[idx];
}

static int rs_is_list(RsValue v) { return rs_deref(v).tag == RS_LIST; }
static int rs_is_callable(RsValue v) { return rs_deref(v).tag == RS_FUNC; }

static void rs_split_call(int nargs, RsValue *args, RsValue *fn_out, RsValue *list_out) {
  int i;
  *fn_out = rs_nil();
  *list_out = rs_nil();
  for (i = 0; i < nargs; i++) {
    RsValue a = rs_deref(args[i]);
    if ((a.tag == RS_LIST || a.tag == RS_DICT) && list_out->tag == RS_NIL) *list_out = a;
    else if (a.tag == RS_FUNC && fn_out->tag == RS_NIL) *fn_out = a;
  }
  if (fn_out->tag == RS_NIL || list_out->tag == RS_NIL) rs_throw("expected (function, list)");
}

static RsList *rs_to_list_copy(RsValue v) {
  RsList *list = rs_list_new();
  size_t i;
  v = rs_deref(v);
  if (v.tag == RS_LIST) {
    for (i = 0; i < v.list->len; i++) rs_list_push(list, v.list->items[i]);
  } else if (v.tag == RS_DICT) {
    for (i = 0; i < v.dict->len; i++) {
      RsList *pair = rs_list_new();
      rs_list_push(pair, v.dict->items[i].key);
      rs_list_push(pair, v.dict->items[i].val);
      rs_list_push(list, rs_list_val(pair));
    }
  } else if (v.tag == RS_STR || v.tag == RS_SYM) {
    for (i = 0; i < v.slen; i++) rs_list_push(list, rs_strn(v.s + i, 1));
  }
  return list;
}

static RsValue rs_call1(RsValue fn, RsValue a) {
  RsValue args[1];
  args[0] = a;
  return rs_call(fn, 1, args);
}

static RsValue rs_call2(RsValue fn, RsValue a, RsValue b) {
  RsValue args[2];
  args[0] = a; args[1] = b;
  return rs_call(fn, 2, args);
}

static int rs_cmp_qsort(const void *pa, const void *pb) {
  return rs_compare(*(const RsValue *)pa, *(const RsValue *)pb);
}

static char *rs_read_all_stdin(size_t *out_len) {
  size_t cap = 8192, len = 0;
  char *buf = rs_xmalloc(cap);
  size_t n;
  while ((n = fread(buf + len, 1, cap - len - 1, stdin)) > 0) {
    len += n;
    if (cap - len < 1024) { cap *= 2; buf = rs_xrealloc(buf, cap); }
  }
  buf[len] = '\0';
  *out_len = len;
  return buf;
}

static char *rs_trim_ws(const char *s, size_t n, size_t *out_n) {
  size_t a = 0, b = n;
  while (a < b && isspace((unsigned char)s[a])) a++;
  while (b > a && isspace((unsigned char)s[b - 1])) b--;
  *out_n = b - a;
  return rs_strdup_len(s + a, b - a);
}

static RsValue rs_string_map(RsValue v, int fn) {
  RsBuf b;
  size_t i;
  buf_init(&b);
  v = rs_deref(v);
  for (i = 0; i < v.slen; i++) {
    unsigned char c = (unsigned char)v.s[i];
    if (fn == 0) buf_putc(&b, (char)toupper(c));
    else if (fn == 1) buf_putc(&b, (char)tolower(c));
    else buf_putc(&b, (char)c);
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

static RsValue rs_replace_str(RsValue v, const char *old_s, size_t old_n, const char *new_s, size_t new_n) {
  RsBuf b;
  size_t i = 0;
  buf_init(&b);
  v = rs_deref(v);
  if (old_n == 0) return v;
  while (i < v.slen) {
    if (i + old_n <= v.slen && memcmp(v.s + i, old_s, old_n) == 0) {
      buf_write(&b, new_s, new_n);
      i += old_n;
    } else {
      buf_putc(&b, v.s[i]);
      i++;
    }
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

static int64_t rs_find_substr(const char *hay, size_t hay_n, const char *needle, size_t needle_n) {
  size_t i;
  if (needle_n == 0) return 0;
  if (needle_n > hay_n) return -1;
  for (i = 0; i + needle_n <= hay_n; i++) {
    if (memcmp(hay + i, needle, needle_n) == 0) return (int64_t)i;
  }
  return -1;
}

static RsList *rs_split_list(RsValue v, const char *sep, size_t sep_n) {
  RsList *out = rs_list_new();
  size_t start = 0, i;
  v = rs_deref(v);
  if (sep_n == 0) {
    for (i = 0; i < v.slen; i++) rs_list_push(out, rs_strn(v.s + i, 1));
    return out;
  }
  for (i = 0; i + sep_n <= v.slen; i++) {
    if (memcmp(v.s + i, sep, sep_n) == 0) {
      rs_list_push(out, rs_strn(v.s + start, i - start));
      i += sep_n - 1;
      start = i + 1;
    }
  }
  rs_list_push(out, rs_strn(v.s + start, v.slen - start));
  return out;
}

static RsValue rs_write_vals(RsValue *args, int nargs, int newline) {
  int i;
  for (i = 0; i < nargs; i++) {
    char *s = rs_to_cstr(args[i], 0);
    if (i) putchar(' ');
    fputs(s, stdout);
    rs_free(s);
  }
  if (newline) putchar('\n');
  fflush(stdout);
  return rs_nil();
}

static void rs_sleep_ms(int64_t ms) {
  if (ms <= 0) return;
#ifdef _WIN32
  Sleep((DWORD)ms);
#else
  struct timespec ts;
  ts.tv_sec = (time_t)(ms / 1000);
  ts.tv_nsec = (long)((ms % 1000) * 1000000);
  nanosleep(&ts, NULL);
#endif
}

static RsValue rs_do_builtin_by_name(const char *name, int nargs, RsValue *args);

#ifndef RS_HAVE_SQLITE
static RsValue rs_sqlite_open(const char *path) { (void)path; rs_throw("sqlite is not available in this build"); return rs_nil(); }
static RsValue rs_sqlite_exec(RsValue handle, const char *sql) { (void)handle; (void)sql; rs_throw("sqlite is not available in this build"); return rs_nil(); }
static RsValue rs_sqlite_query(RsValue handle, const char *sql) { (void)handle; (void)sql; rs_throw("sqlite is not available in this build"); return rs_nil(); }
static void rs_sqlite_close(RsValue handle) { (void)handle; }
#else
static sqlite3 *rs_sqlite_handles[256];
static int rs_sqlite_count = 0;

static RsValue rs_sqlite_open(const char *path) {
  sqlite3 *db = NULL;
  if (rs_sqlite_count >= 256) rs_throw("too many databases open");
  if (sqlite3_open(path, &db) != SQLITE_OK) rs_throw(db ? sqlite3_errmsg(db) : "sqlite open failed");
  rs_sqlite_handles[rs_sqlite_count] = db;
  rs_sqlite_count++;
  return rs_int(rs_sqlite_count);
}

static sqlite3 *rs_sqlite_get(RsValue handle) {
  int64_t h = rs_to_int64(handle);
  if (h < 1 || h > rs_sqlite_count) rs_throw("invalid database handle");
  return rs_sqlite_handles[h - 1];
}

static RsValue rs_sqlite_exec(RsValue handle, const char *sql) {
  sqlite3 *db = rs_sqlite_get(handle);
  char *err = NULL;
  int rc = sqlite3_exec(db, sql, NULL, NULL, &err);
  if (rc != SQLITE_OK) {
    const char *msg = err ? err : sqlite3_errmsg(db);
    rs_throw_value(rs_str(msg));
  }
  return rs_int(0);
}

static RsValue rs_sqlite_query(RsValue handle, const char *sql) {
  sqlite3 *db = rs_sqlite_get(handle);
  sqlite3_stmt *stmt = NULL;
  RsList *rows = rs_list_new();
  int rc = sqlite3_prepare_v2(db, sql, -1, &stmt, NULL);
  if (rc != SQLITE_OK) rs_throw(sqlite3_errmsg(db));
  for (;;) {
    int step = sqlite3_step(stmt);
    int ncols, c;
    RsDict *rowdict;
    if (step != SQLITE_ROW) break;
    if (rows->len >= 10000) break;
    ncols = sqlite3_column_count(stmt);
    rowdict = rs_dict_new();
    for (c = 0; c < ncols; c++) {
      const char *colname = (const char *)sqlite3_column_name(stmt, c);
      int type = sqlite3_column_type(stmt, c);
      RsValue val;
      if (type == SQLITE_INTEGER) val = rs_int(sqlite3_column_int64(stmt, c));
      else if (type == SQLITE_FLOAT) val = rs_float(sqlite3_column_double(stmt, c));
      else if (type == SQLITE_NULL) val = rs_nil();
      else {
        const unsigned char *text = sqlite3_column_text(stmt, c);
        val = text ? rs_str((const char *)text) : rs_nil();
      }
      rs_dict_set(rowdict, rs_str(colname ? colname : ""), val);
    }
    rs_list_push(rows, rs_dict_val(rowdict));
  }
  sqlite3_finalize(stmt);
  return rs_list_val(rows);
}

static void rs_sqlite_close(RsValue handle) {
  sqlite3 *db = rs_sqlite_get(handle);
  sqlite3_close(db);
}
#endif

typedef struct {
  RsSock sock;
#ifdef RS_HAVE_OPENSSL
  SSL *ssl;
  SSL_CTX *ctx;
#endif
  int use_tls;
} RsHttpConn;

static int rs_http_write(RsHttpConn *conn, const unsigned char *data, size_t len) {
  size_t sent = 0;
  while (sent < len) {
    int n;
#ifdef RS_HAVE_OPENSSL
    if (conn->use_tls && conn->ssl) {
      n = SSL_write(conn->ssl, data + sent, (int)(len - sent));
      if (n <= 0) return 0;
      sent += (size_t)n;
      continue;
    }
#endif
    n = (int)send(conn->sock, (const char *)(data + sent), (int)(len - sent), 0);
    if (n <= 0) return 0;
    sent += (size_t)n;
  }
  return 1;
}

static int rs_http_read_some(RsHttpConn *conn, unsigned char *buf, size_t cap) {
  int n;
#ifdef RS_HAVE_OPENSSL
  if (conn->use_tls && conn->ssl) {
    n = SSL_read(conn->ssl, buf, (int)cap);
    return n > 0 ? n : 0;
  }
#endif
#ifdef _WIN32
  n = recv(conn->sock, (char *)buf, (int)cap, 0);
#else
  n = (int)recv(conn->sock, buf, cap, 0);
#endif
  return n > 0 ? n : 0;
}

static void rs_http_close_conn(RsHttpConn *conn) {
#ifdef RS_HAVE_OPENSSL
  if (conn->ssl) SSL_free(conn->ssl);
  if (conn->ctx) SSL_CTX_free(conn->ctx);
#endif
  rs_close_sock(conn->sock);
  rs_free(conn);
}

static RsHttpConn *rs_http_open(const char *host, int port, int use_tls) {
  RsHttpConn *conn = rs_xmalloc(sizeof(RsHttpConn));
  memset(conn, 0, sizeof(*conn));
  conn->use_tls = use_tls;
  conn->sock = rs_tcp_connect(host, port);
  if (conn->sock == (RsSock)-1) { rs_free(conn); return NULL; }
#ifdef RS_HAVE_OPENSSL
  if (use_tls) {
    const SSL_METHOD *meth = TLS_client_method();
    conn->ctx = SSL_CTX_new(meth);
    if (!conn->ctx) { rs_close_sock(conn->sock); rs_free(conn); return NULL; }
    SSL_CTX_set_default_verify_paths(conn->ctx);
    SSL_CTX_set_verify(conn->ctx, SSL_VERIFY_PEER, NULL);
    conn->ssl = SSL_new(conn->ctx);
    if (!conn->ssl) { rs_http_close_conn(conn); return NULL; }
    BIO *bio = BIO_new_socket((int)conn->sock, BIO_NOCLOSE);
    SSL_set_bio(conn->ssl, bio, bio);
    SSL_set_tlsext_host_name(conn->ssl, host);
    SSL_set1_host(conn->ssl, host);
    if (SSL_connect(conn->ssl) != 1) { rs_http_close_conn(conn); return NULL; }
    if (SSL_get_verify_result(conn->ssl) != X509_V_OK) { rs_http_close_conn(conn); return NULL; }
  }
#else
  if (use_tls) { rs_close_sock(conn->sock); rs_free(conn); return NULL; }
#endif
  return conn;
}

static int rs_parse_url(const char *url, char *scheme, size_t scheme_cap, char *host, size_t host_cap, int *port, const char **path_out) {
  const char *p = url;
  const char *slash;
  const char *colon;
  size_t n;
  int is_https = 0;
  if (strncmp(p, "https://", 8) == 0) { is_https = 1; p += 8; }
  else if (strncmp(p, "http://", 7) == 0) { p += 7; }
  else return 0;
  snprintf(scheme, scheme_cap, "%s", is_https ? "https" : "http");
  slash = strchr(p, '/');
  colon = strchr(p, ':');
  *port = is_https ? 443 : 80;
  if (colon && (!slash || colon < slash)) {
    n = (size_t)(colon - p);
    if (n >= host_cap) n = host_cap - 1;
    memcpy(host, p, n);
    host[n] = '\0';
    *port = atoi(colon + 1);
    *path_out = slash ? slash : "/";
  } else {
    n = slash ? (size_t)(slash - p) : strlen(p);
    if (n >= host_cap) n = host_cap - 1;
    memcpy(host, p, n);
    host[n] = '\0';
    *path_out = slash ? slash : "/";
  }
  return 1;
}

static void rs_http_read_all(RsHttpConn *conn, RsBuf *out) {
  unsigned char buf[8192];
  int n;
  while ((n = rs_http_read_some(conn, buf, sizeof(buf))) > 0) buf_write(out, (const char *)buf, (size_t)n);
}

static RsValue rs_http_request(const char *method, const char *url, const char *body, RsDict *headers) {
  char scheme[16];
  char host[512];
  int port = 80;
  const char *path = "/";
  RsHttpConn *conn;
  RsBuf req;
  RsBuf raw;
  RsValue result_dict;
  RsDict *hdict;
  RsList *empty;
  (void)headers;
  if (!rs_socket_init()) rs_throw("socket init failed");
  if (!rs_parse_url(url, scheme, sizeof(scheme), host, sizeof(host), &port, &path))
    rs_throw("invalid url");
  conn = rs_http_open(host, port, strcmp(scheme, "https") == 0);
  if (!conn) rs_throw("cannot connect");
  buf_init(&req);
  buf_printf(&req, "%s %s HTTP/1.1\r\nHost: %s\r\nUser-Agent: raskell/1.0\r\nAccept: text/html\r\n", method, path, host);
  if (headers) {
    size_t i;
    for (i = 0; i < headers->len; i++) {
      char *k = rs_to_cstr(headers->items[i].key, 0);
      char *v = rs_to_cstr(headers->items[i].val, 0);
      buf_printf(&req, "%s: %s\r\n", k, v);
      rs_free(k); rs_free(v);
    }
  }
  if (body && body[0]) buf_printf(&req, "Content-Length: %zu\r\n", strlen(body));
  buf_puts(&req, "Connection: close\r\n\r\n");
  if (body && body[0]) buf_puts(&req, body);
  rs_http_write(conn, (const unsigned char *)req.data, req.len);
  rs_free(req.data);
  buf_init(&raw);
  rs_http_read_all(conn, &raw);
  rs_http_close_conn(conn);
  {
    char *text = raw.data ? raw.data : rs_strdup("");
    const char *body_start = strstr(text, "\r\n\r\n");
    char *headers_text;
    int status = 0;
    const char *body_text;
    RsDict *resp_headers = rs_dict_new();
    if (body_start) {
      headers_text = rs_strdup_len(text, (size_t)(body_start - text));
      body_text = body_start + 4;
    } else {
      headers_text = rs_strdup(text);
      body_text = "";
    }
    {
      const char *p = headers_text;
      char *line_end = strstr(p, "\r\n");
      if (line_end) {
        char *sp = strchr(p, ' ');
        if (sp) status = atoi(sp + 1);
      }
    }
    {
      char *copy = rs_strdup(headers_text);
      char *save = NULL;
      char *line = strtok_r(copy, "\r\n", &save);
      int first = 1;
      while (line) {
        if (!first) {
          char *colon = strchr(line, ':');
          if (colon) {
            *colon = '\0';
            char *v = colon + 1;
            while (*v == ' ') v++;
            rs_dict_set(resp_headers, rs_str(line), rs_str(v));
          }
        }
        first = 0;
        line = strtok_r(NULL, "\r\n", &save);
      }
      rs_free(copy);
    }
    hdict = resp_headers;
    result_dict = rs_make(RS_DICT);
    rs_dict_set(hdict, rs_str("status"), rs_int(status));
    rs_dict_set(hdict, rs_str("body"), rs_str(body_text));
    rs_dict_set(hdict, rs_str("headers"), rs_dict_val(resp_headers));
    rs_dict_set(hdict, rs_str("ok"), rs_bool(status >= 200 && status < 300));
    rs_dict_set(hdict, rs_str("raw"), rs_str(text));
    empty = rs_list_new();
    (void)empty;
    rs_free(headers_text);
    return result_dict;
  }
}

static RsValue rs_builtin_by_name(const char *name, int nargs, RsValue *args) {
  int id = rs_builtin_id(name);
  if (id < 0) rs_throw("unknown builtin");
  return rs_builtin_dispatch(id, nargs, args);
}

static void rs_require_args(const char *name, int nargs, int want) {
  if (nargs != want) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects %d argument(s), got %d", name, want, nargs);
    rs_throw_value(rs_str(b.data ? b.data : "arity error"));
  }
}

static RsValue rs_first_arg(int nargs, RsValue *args) {
  if (nargs < 1) rs_throw("missing argument");
  return args[0];
}

static RsValue rs_string_of(RsValue v) {
  char *s = rs_to_cstr(v, 0);
  RsValue out = rs_str(s);
  rs_free(s);
  return out;
}

static int rs_callable_arity(RsValue fn) {
  fn = rs_deref(fn);
  if (fn.tag == RS_FUNC && fn.fn->code >= 0 && fn.fn->code < rs_code_count) return rs_code_arities[fn.fn->code];
  return -1;
}

static RsValue rs_call_key_val(RsValue fn, RsValue k, RsValue v) {
  if (rs_callable_arity(fn) == 1) {
    RsList *pair = rs_list_new();
    rs_list_push(pair, k);
    rs_list_push(pair, v);
    return rs_call1(fn, rs_list_val(pair));
  }
  return rs_call2(fn, k, v);
}

static RsValue rs_map_impl(int nargs, RsValue *args) {
  RsValue fn, coll;
  rs_split_call(nargs, args, &fn, &coll);
  coll = rs_deref(coll);
  if (coll.tag == RS_DICT) {
    RsList *out = rs_list_new();
    size_t i;
    for (i = 0; i < coll.dict->len; i++)
      rs_list_push(out, rs_call_key_val(fn, coll.dict->items[i].key, coll.dict->items[i].val));
    return rs_list_val(out);
  }
  {
    RsList *out = rs_list_new();
    size_t i;
    for (i = 0; i < coll.list->len; i++) rs_list_push(out, rs_call1(fn, coll.list->items[i]));
    return rs_list_val(out);
  }
}

static RsValue rs_filter_impl(int nargs, RsValue *args, int keep) {
  RsValue fn, coll;
  rs_split_call(nargs, args, &fn, &coll);
  coll = rs_deref(coll);
  if (coll.tag == RS_DICT) {
    RsDict *out = rs_dict_new();
    size_t i;
    for (i = 0; i < coll.dict->len; i++) {
      RsValue r = rs_call_key_val(fn, coll.dict->items[i].key, coll.dict->items[i].val);
      if (rs_truthy(r) == keep) rs_dict_set(out, coll.dict->items[i].key, coll.dict->items[i].val);
    }
    return rs_dict_val(out);
  }
  {
    RsList *out = rs_list_new();
    size_t i;
    for (i = 0; i < coll.list->len; i++) {
      RsValue r = rs_call1(fn, coll.list->items[i]);
      if (rs_truthy(r) == keep) rs_list_push(out, coll.list->items[i]);
    }
    return rs_list_val(out);
  }
}

typedef struct {
  void **ptrs;
  size_t n, cap, bytes;
} RsRegion;

static RsRegion *rs_regions[1024];
static int rs_region_count = 0;

typedef struct {
  char *data;
  size_t len, cap;
} RsStrBuf;

static RsStrBuf *rs_strbufs[1024];
static int rs_strbuf_count = 0;

typedef struct {
  RsValue *items;
  size_t len, cap;
} RsArr;

static RsArr *rs_arrays[1024];
static int rs_array_count = 0;

static FILE *rs_io_handles[256];
static int rs_io_count = 0;

static void *rs_ffi_libs[128];
static void *rs_ffi_syms[1024];
static int rs_ffi_lib_count = 0;
static int rs_ffi_sym_count = 0;

static RsValue rs_alloc_hook;
static int rs_in_alloc_event = 0;

static void rs_alloc_event(const char *kind, size_t bytes) {
  if (rs_in_alloc_event) return;
  if (rs_alloc_hook.tag != RS_FUNC) return;
  rs_in_alloc_event = 1;
  {
    RsValue args[2];
    args[0] = rs_str(kind);
    args[1] = rs_int((int64_t)bytes);
    (void)rs_call(rs_alloc_hook, 2, args);
  }
  rs_in_alloc_event = 0;
}

static int rs_region_handle(RsValue v) {
  int64_t h = rs_to_int64(v);
  if (h < 1 || h > rs_region_count) rs_throw("invalid region handle");
  return (int)h - 1;
}

static int rs_size_class(size_t n) {
  int c = 0;
  while (n > 1 && c < 63) { n >>= 1; c++; }
  return c;
}

static void rs_exit_cleanup(void) {
  size_t i;
  size_t leaked = 0;
  size_t bytes = 0;
  size_t classes[64];
  int pass;
  if (rs_leak_report) {
    memset(classes, 0, sizeof(classes));
    rs_track_lock();
    for (i = 0; rs_track_tbl && i < rs_track_cap; i++) {
      void *p = rs_track_tbl[i].ptr;
      if (p == NULL || p == RS_TRACK_TOMB) continue;
      leaked++;
      bytes += rs_track_tbl[i].size;
      classes[rs_size_class(rs_track_tbl[i].size)]++;
    }
    rs_track_unlock();
    fprintf(stderr, "raskell: leak report: %zu blocks, %zu bytes\n", leaked, bytes);
    for (pass = 0; pass < 5; pass++) {
      int best = -1;
      size_t c;
      for (c = 0; c < 64; c++) {
        if (classes[c] > 0 && (best < 0 || classes[c] > classes[(size_t)best])) best = (int)c;
      }
      if (best < 0) break;
      fprintf(stderr, "raskell: size class %d (>=%llu bytes): %zu blocks\n", best,
        (unsigned long long)1 << best, classes[(size_t)best]);
      classes[(size_t)best] = 0;
    }
  }
  for (i = 0; i < (size_t)rs_region_count; i++) {
    RsRegion *reg = rs_regions[i];
    size_t k;
    if (!reg) continue;
    for (k = 0; k < reg->n; k++) rs_free(reg->ptrs[k]);
    rs_free(reg->ptrs);
    rs_free(reg);
    rs_regions[i] = NULL;
  }
}

static int rs_strbuf_handle(RsValue v) {
  int64_t h = rs_to_int64(v);
  if (h < 1 || h > rs_strbuf_count) rs_throw("invalid strbuf handle");
  return (int)h - 1;
}

static int rs_array_handle(RsValue v) {
  int64_t h = rs_to_int64(v);
  if (h < 1 || h > rs_array_count) rs_throw("invalid array handle");
  return (int)h - 1;
}

static int rs_io_handle(RsValue v) {
  int64_t h = rs_to_int64(v);
  if (h < 1 || h > rs_io_count || !rs_io_handles[h - 1]) rs_throw("invalid io handle");
  return (int)h - 1;
}

static void *rs_ffi_sym_ptr(RsValue v) {
  int64_t h = rs_to_int64(v);
  if (h < 1 || h > rs_ffi_sym_count) rs_throw("invalid ffi symbol handle");
  return rs_ffi_syms[h - 1];
}

#define RS_FFI_MAX 4

#define RS_FFI_DEF(nm, ret, ftype, ...) \
  static ret nm(void *fp, int64_t *iv, double *dv) { (void)iv; (void)dv; return ((ftype)fp)__VA_ARGS__; }

typedef int64_t (*RsFfiG0Ri)(void);
typedef double (*RsFfiG0Rd)(void);

typedef int64_t (*RsFfig1Ri)(int64_t);
typedef double (*RsFfig1Rd)(int64_t);
typedef int64_t (*RsFfid1Ri)(double);
typedef double (*RsFfid1Rd)(double);

typedef int64_t (*RsFfig2Ri)(int64_t, int64_t);
typedef double (*RsFfig2Rd)(int64_t, int64_t);
typedef int64_t (*RsFfigd2Ri)(int64_t, double);
typedef double (*RsFfigd2Rd)(int64_t, double);
typedef int64_t (*RsFfidg2Ri)(double, int64_t);
typedef double (*RsFfidg2Rd)(double, int64_t);
typedef int64_t (*RsFfid2Ri)(double, double);
typedef double (*RsFfid2Rd)(double, double);

typedef int64_t (*RsFfig3Ri)(int64_t, int64_t, int64_t);
typedef double (*RsFfig3Rd)(int64_t, int64_t, int64_t);
typedef int64_t (*RsFfiggd3Ri)(int64_t, int64_t, double);
typedef double (*RsFfiggd3Rd)(int64_t, int64_t, double);
typedef int64_t (*RsFfigdg3Ri)(int64_t, double, int64_t);
typedef double (*RsFfigdg3Rd)(int64_t, double, int64_t);
typedef int64_t (*RsFfigdd3Ri)(int64_t, double, double);
typedef double (*RsFfigdd3Rd)(int64_t, double, double);
typedef int64_t (*RsFfidgg3Ri)(double, int64_t, int64_t);
typedef double (*RsFfidgg3Rd)(double, int64_t, int64_t);
typedef int64_t (*RsFfidgd3Ri)(double, int64_t, double);
typedef double (*RsFfidgd3Rd)(double, int64_t, double);
typedef int64_t (*RsFfiddg3Ri)(double, double, int64_t);
typedef double (*RsFfiddg3Rd)(double, double, int64_t);
typedef int64_t (*RsFfid3Ri)(double, double, double);
typedef double (*RsFfid3Rd)(double, double, double);

typedef int64_t (*RsFfig4Ri)(int64_t, int64_t, int64_t, int64_t);
typedef double (*RsFfig4Rd)(int64_t, int64_t, int64_t, int64_t);
typedef int64_t (*RsFfigggd4Ri)(int64_t, int64_t, int64_t, double);
typedef double (*RsFfigggd4Rd)(int64_t, int64_t, int64_t, double);
typedef int64_t (*RsFfiggdg4Ri)(int64_t, int64_t, double, int64_t);
typedef double (*RsFfiggdg4Rd)(int64_t, int64_t, double, int64_t);
typedef int64_t (*RsFfiggdd4Ri)(int64_t, int64_t, double, double);
typedef double (*RsFfiggdd4Rd)(int64_t, int64_t, double, double);
typedef int64_t (*RsFfigdgg4Ri)(int64_t, double, int64_t, int64_t);
typedef double (*RsFfigdgg4Rd)(int64_t, double, int64_t, int64_t);
typedef int64_t (*RsFfigdgd4Ri)(int64_t, double, int64_t, double);
typedef double (*RsFfigdgd4Rd)(int64_t, double, int64_t, double);
typedef int64_t (*RsFfigddg4Ri)(int64_t, double, double, int64_t);
typedef double (*RsFfigddg4Rd)(int64_t, double, double, int64_t);
typedef int64_t (*RsFfigddd4Ri)(int64_t, double, double, double);
typedef double (*RsFfigddd4Rd)(int64_t, double, double, double);
typedef int64_t (*RsFfidggg4Ri)(double, int64_t, int64_t, int64_t);
typedef double (*RsFfidggg4Rd)(double, int64_t, int64_t, int64_t);
typedef int64_t (*RsFfidggd4Ri)(double, int64_t, int64_t, double);
typedef double (*RsFfidggd4Rd)(double, int64_t, int64_t, double);
typedef int64_t (*RsFfidgdg4Ri)(double, int64_t, double, int64_t);
typedef double (*RsFfidgdg4Rd)(double, int64_t, double, int64_t);
typedef int64_t (*RsFfidgdd4Ri)(double, int64_t, double, double);
typedef double (*RsFfidgdd4Rd)(double, int64_t, double, double);
typedef int64_t (*RsFfiddgg4Ri)(double, double, int64_t, int64_t);
typedef double (*RsFfiddgg4Rd)(double, double, int64_t, int64_t);
typedef int64_t (*RsFfiddgd4Ri)(double, double, int64_t, double);
typedef double (*RsFfiddgd4Rd)(double, double, int64_t, double);
typedef int64_t (*RsFfidddg4Ri)(double, double, double, int64_t);
typedef double (*RsFfidddg4Rd)(double, double, double, int64_t);
typedef int64_t (*RsFfid4Ri)(double, double, double, double);
typedef double (*RsFfid4Rd)(double, double, double, double);

RS_FFI_DEF(rs_ffi_g1_ri, int64_t, RsFfig1Ri, (iv[0]))
RS_FFI_DEF(rs_ffi_g1_rd, double, RsFfig1Rd, (iv[0]))
RS_FFI_DEF(rs_ffi_d1_ri, int64_t, RsFfid1Ri, (dv[0]))
RS_FFI_DEF(rs_ffi_d1_rd, double, RsFfid1Rd, (dv[0]))
RS_FFI_DEF(rs_ffi_g2_ri, int64_t, RsFfig2Ri, (iv[0], iv[1]))
RS_FFI_DEF(rs_ffi_g2_rd, double, RsFfig2Rd, (iv[0], iv[1]))
RS_FFI_DEF(rs_ffi_gd2_ri, int64_t, RsFfigd2Ri, (iv[0], dv[1]))
RS_FFI_DEF(rs_ffi_gd2_rd, double, RsFfigd2Rd, (iv[0], dv[1]))
RS_FFI_DEF(rs_ffi_dg2_ri, int64_t, RsFfidg2Ri, (dv[0], iv[1]))
RS_FFI_DEF(rs_ffi_dg2_rd, double, RsFfidg2Rd, (dv[0], iv[1]))
RS_FFI_DEF(rs_ffi_d2_ri, int64_t, RsFfid2Ri, (dv[0], dv[1]))
RS_FFI_DEF(rs_ffi_d2_rd, double, RsFfid2Rd, (dv[0], dv[1]))
RS_FFI_DEF(rs_ffi_g3_ri, int64_t, RsFfig3Ri, (iv[0], iv[1], iv[2]))
RS_FFI_DEF(rs_ffi_g3_rd, double, RsFfig3Rd, (iv[0], iv[1], iv[2]))
RS_FFI_DEF(rs_ffi_ggd3_ri, int64_t, RsFfiggd3Ri, (iv[0], iv[1], dv[2]))
RS_FFI_DEF(rs_ffi_ggd3_rd, double, RsFfiggd3Rd, (iv[0], iv[1], dv[2]))
RS_FFI_DEF(rs_ffi_gdg3_ri, int64_t, RsFfigdg3Ri, (iv[0], dv[1], iv[2]))
RS_FFI_DEF(rs_ffi_gdg3_rd, double, RsFfigdg3Rd, (iv[0], dv[1], iv[2]))
RS_FFI_DEF(rs_ffi_gdd3_ri, int64_t, RsFfigdd3Ri, (iv[0], dv[1], dv[2]))
RS_FFI_DEF(rs_ffi_gdd3_rd, double, RsFfigdd3Rd, (iv[0], dv[1], dv[2]))
RS_FFI_DEF(rs_ffi_dgg3_ri, int64_t, RsFfidgg3Ri, (dv[0], iv[1], iv[2]))
RS_FFI_DEF(rs_ffi_dgg3_rd, double, RsFfidgg3Rd, (dv[0], iv[1], iv[2]))
RS_FFI_DEF(rs_ffi_dgd3_ri, int64_t, RsFfidgd3Ri, (dv[0], iv[1], dv[2]))
RS_FFI_DEF(rs_ffi_dgd3_rd, double, RsFfidgd3Rd, (dv[0], iv[1], dv[2]))
RS_FFI_DEF(rs_ffi_ddg3_ri, int64_t, RsFfiddg3Ri, (dv[0], dv[1], iv[2]))
RS_FFI_DEF(rs_ffi_ddg3_rd, double, RsFfiddg3Rd, (dv[0], dv[1], iv[2]))
RS_FFI_DEF(rs_ffi_d3_ri, int64_t, RsFfid3Ri, (dv[0], dv[1], dv[2]))
RS_FFI_DEF(rs_ffi_d3_rd, double, RsFfid3Rd, (dv[0], dv[1], dv[2]))
RS_FFI_DEF(rs_ffi_g4_ri, int64_t, RsFfig4Ri, (iv[0], iv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_g4_rd, double, RsFfig4Rd, (iv[0], iv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_gggd4_ri, int64_t, RsFfigggd4Ri, (iv[0], iv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_gggd4_rd, double, RsFfigggd4Rd, (iv[0], iv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_ggdg4_ri, int64_t, RsFfiggdg4Ri, (iv[0], iv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_ggdg4_rd, double, RsFfiggdg4Rd, (iv[0], iv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_ggdd4_ri, int64_t, RsFfiggdd4Ri, (iv[0], iv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_ggdd4_rd, double, RsFfiggdd4Rd, (iv[0], iv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_gdgg4_ri, int64_t, RsFfigdgg4Ri, (iv[0], dv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_gdgg4_rd, double, RsFfigdgg4Rd, (iv[0], dv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_gdgd4_ri, int64_t, RsFfigdgd4Ri, (iv[0], dv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_gdgd4_rd, double, RsFfigdgd4Rd, (iv[0], dv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_gddg4_ri, int64_t, RsFfigddg4Ri, (iv[0], dv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_gddg4_rd, double, RsFfigddg4Rd, (iv[0], dv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_gddd4_ri, int64_t, RsFfigddd4Ri, (iv[0], dv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_gddd4_rd, double, RsFfigddd4Rd, (iv[0], dv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_dggg4_ri, int64_t, RsFfidggg4Ri, (dv[0], iv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_dggg4_rd, double, RsFfidggg4Rd, (dv[0], iv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_dggd4_ri, int64_t, RsFfidggd4Ri, (dv[0], iv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_dggd4_rd, double, RsFfidggd4Rd, (dv[0], iv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_dgdg4_ri, int64_t, RsFfidgdg4Ri, (dv[0], iv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_dgdg4_rd, double, RsFfidgdg4Rd, (dv[0], iv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_dgdd4_ri, int64_t, RsFfidgdd4Ri, (dv[0], iv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_dgdd4_rd, double, RsFfidgdd4Rd, (dv[0], iv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_ddgg4_ri, int64_t, RsFfiddgg4Ri, (dv[0], dv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_ddgg4_rd, double, RsFfiddgg4Rd, (dv[0], dv[1], iv[2], iv[3]))
RS_FFI_DEF(rs_ffi_ddgd4_ri, int64_t, RsFfiddgd4Ri, (dv[0], dv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_ddgd4_rd, double, RsFfiddgd4Rd, (dv[0], dv[1], iv[2], dv[3]))
RS_FFI_DEF(rs_ffi_dddg4_ri, int64_t, RsFfidddg4Ri, (dv[0], dv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_dddg4_rd, double, RsFfidddg4Rd, (dv[0], dv[1], dv[2], iv[3]))
RS_FFI_DEF(rs_ffi_d4_ri, int64_t, RsFfid4Ri, (dv[0], dv[1], dv[2], dv[3]))
RS_FFI_DEF(rs_ffi_d4_rd, double, RsFfid4Rd, (dv[0], dv[1], dv[2], dv[3]))

static int64_t rs_ffi_g0_ri(void *fp, int64_t *iv, double *dv) { (void)iv; (void)dv; return ((RsFfiG0Ri)fp)(); }
static double rs_ffi_g0_rd(void *fp, int64_t *iv, double *dv) { (void)iv; (void)dv; return ((RsFfiG0Rd)fp)(); }

static char *rs_ffi_cstr(RsValue v) {
  char *out;
  v = rs_deref(v);
  if (v.tag != RS_STR && v.tag != RS_SYM) rs_throw("ffi string argument expected");
  out = rs_xmalloc(v.slen + 1);
  memcpy(out, v.s, v.slen);
  out[v.slen] = '\0';
  return out;
}

static int rs_ffi_arg_kind(char c) {
  if (c == 'd') return 2;
  return 1;
}

static RsValue rs_ext_need_str(const char *what, RsValue v) {
  v = rs_deref(v);
  if (v.tag != RS_STR && v.tag != RS_SYM) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a String, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  return v;
}

static RsValue rs_ext_need_list(const char *what, RsValue v) {
  v = rs_deref(v);
  if (v.tag != RS_LIST) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a List, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  return v;
}

static RsValue rs_ext_need_dict(const char *what, RsValue v) {
  v = rs_deref(v);
  if (v.tag != RS_DICT) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a Dict, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  return v;
}

static int64_t rs_ext_need_int(const char *what, RsValue v) {
  v = rs_deref(v);
  if (v.tag != RS_INT) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects an Int, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  return v.i;
}

static double rs_ext_need_num(const char *what, RsValue v) {
  v = rs_deref(v);
  if (v.tag == RS_INT) return (double)v.i;
  if (v.tag == RS_FLOAT) return v.f;
  {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a Number, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  return 0;
}

static RsValue rs_ext_str_reverse(RsValue v) {
  RsBuf b;
  size_t i;
  buf_init(&b);
  for (i = v.slen; i > 0; i--) buf_putc(&b, v.s[i - 1]);
  return rs_strn(b.data ? b.data : "", b.len);
}

static RsValue rs_ext_str_repeat(RsValue v, int64_t n) {
  RsBuf b;
  int64_t k;
  buf_init(&b);
  for (k = 0; k < n; k++) buf_write(&b, v.s, v.slen);
  return rs_strn(b.data ? b.data : "", b.len);
}

static char rs_ext_pad_char(RsValue chv) {
  chv = rs_deref(chv);
  if (chv.tag == RS_STR || chv.tag == RS_SYM) {
    if (chv.slen > 0) return chv.s[0];
    return ' ';
  }
  if (chv.tag == RS_NIL) return ' ';
  rs_throw("pad expects a String pad character");
  return ' ';
}

static RsValue rs_ext_str_pad(RsValue v, int64_t width, int left, RsValue chv) {
  RsBuf b;
  char pad = rs_ext_pad_char(chv);
  int64_t k;
  int64_t need = width > (int64_t)v.slen ? width - (int64_t)v.slen : 0;
  buf_init(&b);
  if (left) {
    for (k = 0; k < need; k++) buf_putc(&b, pad);
    buf_write(&b, v.s, v.slen);
  } else {
    buf_write(&b, v.s, v.slen);
    for (k = 0; k < need; k++) buf_putc(&b, pad);
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

static RsValue rs_ext_str_trim_dir(RsValue v, int dir) {
  size_t start = 0;
  size_t end = v.slen;
  if (dir <= 0) while (start < end && isspace((unsigned char)v.s[start])) start++;
  if (dir >= 0) while (end > start && isspace((unsigned char)v.s[end - 1])) end--;
  return rs_strn(v.s + start, end - start);
}

static int64_t rs_ext_count_sub(const char *hay, size_t hay_n, const char *needle, size_t needle_n) {
  int64_t total = 0;
  size_t i = 0;
  if (needle_n == 0 || needle_n > hay_n) return 0;
  while (i + needle_n <= hay_n) {
    if (memcmp(hay + i, needle, needle_n) == 0) { total++; i += needle_n; }
    else i++;
  }
  return total;
}

static int rs_ext_str_any_edge(RsValue v, RsValue prefixes, int want_start) {
  size_t i;
  prefixes = rs_deref(prefixes);
  if (prefixes.tag != RS_LIST) rs_throw("edge match expects a List of strings");
  for (i = 0; i < prefixes.list->len; i++) {
    RsValue p = rs_ext_need_str("edge match item", prefixes.list->items[i]);
    if (want_start) {
      if (v.slen >= p.slen && memcmp(v.s, p.s, p.slen) == 0) return 1;
    } else {
      if (v.slen >= p.slen && memcmp(v.s + v.slen - p.slen, p.s, p.slen) == 0) return 1;
    }
  }
  return 0;
}

static RsValue rs_ext_str_title(RsValue v) {
  RsBuf b;
  size_t i;
  int word_start = 1;
  buf_init(&b);
  for (i = 0; i < v.slen; i++) {
    unsigned char c = (unsigned char)v.s[i];
    if (word_start) buf_putc(&b, (char)toupper(c));
    else buf_putc(&b, (char)tolower(c));
    word_start = !(isalnum(c) || c == '\'');
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

typedef struct {
  char **words;
  size_t len;
  size_t cap;
} RsWordList;

static void rs_ext_words_add(RsWordList *wl, const char *start, size_t n) {
  if (n == 0) return;
  if (wl->len >= wl->cap) {
    wl->cap = wl->cap ? wl->cap * 2 : 16;
    wl->words = rs_xrealloc(wl->words, sizeof(char *) * wl->cap);
  }
  wl->words[wl->len++] = rs_strdup_len(start, n);
}

static void rs_ext_split_words(RsValue v, RsWordList *wl) {
  size_t i;
  size_t start = 0;
  memset(wl, 0, sizeof(*wl));
  for (i = 0; i <= v.slen; i++) {
    unsigned char c = i < v.slen ? (unsigned char)v.s[i] : 0;
    if (i == v.slen || !isalnum(c)) {
      rs_ext_words_add(wl, v.s + start, i - start);
      start = i + 1;
    }
  }
}

static RsValue rs_ext_str_camel(RsValue v) {
  RsWordList wl;
  RsBuf b;
  RsValue out;
  size_t i;
  rs_ext_split_words(v, &wl);
  buf_init(&b);
  for (i = 0; i < wl.len; i++) {
    const char *w = wl.words[i];
    size_t n = strlen(w);
    size_t k;
    if (b.len == 0) {
      for (k = 0; k < n; k++) buf_putc(&b, (char)tolower((unsigned char)w[k]));
    } else {
      buf_putc(&b, (char)toupper((unsigned char)w[0]));
      for (k = 1; k < n; k++) buf_putc(&b, (char)tolower((unsigned char)w[k]));
    }
  }
  out = rs_strn(b.data ? b.data : "", b.len);
  for (i = 0; i < wl.len; i++) rs_free(wl.words[i]);
  rs_free(wl.words);
  return out;
}

static RsValue rs_ext_str_delim_case(RsValue v, char delim) {
  RsBuf b;
  size_t i;
  buf_init(&b);
  for (i = 0; i < v.slen; i++) {
    unsigned char c = (unsigned char)v.s[i];
    if (!isalnum(c)) {
      if (b.len > 0 && b.data[b.len - 1] != delim) buf_putc(&b, delim);
      continue;
    }
    if (isupper(c)) {
      int insert = 0;
      if (i > 0 && b.len > 0 && b.data[b.len - 1] != delim) {
        unsigned char prev = (unsigned char)v.s[i - 1];
        unsigned char next = i + 1 < v.slen ? (unsigned char)v.s[i + 1] : 0;
        if (islower(prev) || isdigit(prev) || islower(next)) insert = 1;
      }
      if (insert) buf_putc(&b, delim);
      buf_putc(&b, (char)tolower(c));
    } else {
      buf_putc(&b, (char)tolower(c));
    }
  }
  if (b.len > 0 && b.data[b.len - 1] == delim) {
    b.len--;
    b.data[b.len] = '\0';
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

static int64_t rs_ext_gcd_i64(int64_t a, int64_t b) {
  uint64_t x = a < 0 ? (uint64_t)(0ULL - (uint64_t)a) : (uint64_t)a;
  uint64_t y = b < 0 ? (uint64_t)(0ULL - (uint64_t)b) : (uint64_t)b;
  while (y) { uint64_t t = x % y; x = y; y = t; }
  return (int64_t)x;
}

static double rs_ext_round_half_away(double scaled) {
  if (scaled >= 0) return floor(scaled + 0.5);
  return -floor(-scaled + 0.5);
}

static RsValue rs_ext_num_round_to(double x, int64_t n) {
  double factor;
  int64_t k;
  if (isnan(x) || isinf(x)) return rs_float(x);
  factor = 1;
  for (k = 0; k < n; k++) factor *= 10;
  return rs_float(rs_ext_round_half_away(x * factor) / factor);
}

static int64_t rs_ext_pow10_i64(int64_t n) {
  int64_t result = 1;
  int64_t k;
  for (k = 0; k < n; k++) result *= 10;
  return result;
}

static int64_t rs_ext_list_int_fold(RsValue v, const char *what, int product) {
  size_t i;
  int64_t acc = product ? 1 : 0;
  v = rs_deref(v);
  if (v.tag != RS_LIST) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a List, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  for (i = 0; i < v.list->len; i++) {
    RsValue x = rs_deref(v.list->items[i]);
    if (x.tag != RS_INT) {
      RsBuf b;
      buf_init(&b);
      buf_printf(&b, "%s expects Int elements, got %s", what, rs_type_name(x));
      rs_throw_value(rs_str(b.data ? b.data : "type error"));
    }
    if (product) acc = (int64_t)((uint64_t)acc * (uint64_t)x.i);
    else acc = (int64_t)((uint64_t)acc + (uint64_t)x.i);
  }
  return acc;
}

static int64_t rs_ext_list_edge_idx(RsValue v, const char *what, int want_min) {
  size_t i;
  size_t best;
  v = rs_deref(v);
  if (v.tag != RS_LIST) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s expects a List, got %s", what, rs_type_name(v));
    rs_throw_value(rs_str(b.data ? b.data : "type error"));
  }
  if (v.list->len == 0) {
    RsBuf b;
    buf_init(&b);
    buf_printf(&b, "%s of empty list", what);
    rs_throw_value(rs_str(b.data ? b.data : "empty list"));
  }
  best = 0;
  for (i = 1; i < v.list->len; i++) {
    int c = rs_compare(v.list->items[i], v.list->items[best]);
    if (want_min ? c < 0 : c > 0) best = i;
  }
  return (int64_t)best;
}

static int64_t rs_ext_list_find(RsValue v, RsValue needle) {
  size_t i;
  v = rs_deref(v);
  if (v.tag != RS_LIST) rs_throw("list_contains_idx expects a List");
  for (i = 0; i < v.list->len; i++) if (rs_equal(v.list->items[i], needle)) return (int64_t)i;
  return -1;
}

static RsValue rs_ext_dict_merge3(RsValue a, RsValue b, RsValue c) {
  RsDict *out = rs_dict_new();
  size_t i;
  a = rs_ext_need_dict("dict_merge3", a);
  b = rs_ext_need_dict("dict_merge3", b);
  c = rs_ext_need_dict("dict_merge3", c);
  for (i = 0; i < a.dict->len; i++) rs_dict_set(out, a.dict->items[i].key, a.dict->items[i].val);
  for (i = 0; i < b.dict->len; i++) rs_dict_set(out, b.dict->items[i].key, b.dict->items[i].val);
  for (i = 0; i < c.dict->len; i++) rs_dict_set(out, c.dict->items[i].key, c.dict->items[i].val);
  return rs_dict_val(out);
}

static RsValue rs_ext_list_chunk(RsValue v, int64_t n) {
  RsList *out;
  size_t start;
  v = rs_ext_need_list("list_chunk", v);
  if (n <= 0) rs_throw("list_chunk expects a positive chunk size");
  out = rs_list_new();
  for (start = 0; start < v.list->len; start += (size_t)n) {
    RsList *part = rs_list_new();
    size_t j;
    for (j = start; j < v.list->len && j - start < (size_t)n; j++) rs_list_push(part, v.list->items[j]);
    rs_list_push(out, rs_list_val(part));
  }
  return rs_list_val(out);
}

static RsValue rs_ext_list_windows(RsValue v, int64_t n) {
  RsList *out;
  size_t start;
  v = rs_ext_need_list("list_windows", v);
  if (n <= 0) rs_throw("list_windows expects a positive window size");
  out = rs_list_new();
  if ((size_t)n <= v.list->len) {
    for (start = 0; start + (size_t)n <= v.list->len; start++) {
      RsList *win = rs_list_new();
      int64_t j;
      for (j = 0; j < n; j++) rs_list_push(win, v.list->items[start + (size_t)j]);
      rs_list_push(out, rs_list_val(win));
    }
  }
  return rs_list_val(out);
}

static RsValue rs_ext_list_zip3(RsValue a, RsValue b, RsValue c) {
  RsList *out;
  size_t j;
  size_t lim;
  a = rs_ext_need_list("list_zip3", a);
  b = rs_ext_need_list("list_zip3", b);
  c = rs_ext_need_list("list_zip3", c);
  lim = a.list->len < b.list->len ? a.list->len : b.list->len;
  if (c.list->len < lim) lim = c.list->len;
  out = rs_list_new();
  for (j = 0; j < lim; j++) {
    RsList *triple = rs_list_new();
    rs_list_push(triple, a.list->items[j]);
    rs_list_push(triple, b.list->items[j]);
    rs_list_push(triple, c.list->items[j]);
    rs_list_push(out, rs_list_val(triple));
  }
  return rs_list_val(out);
}

static RsValue rs_ext_list_flatten1(RsValue v) {
  RsList *out;
  size_t i;
  v = rs_ext_need_list("list_flatten1", v);
  out = rs_list_new();
  for (i = 0; i < v.list->len; i++) {
    RsValue x = rs_deref(v.list->items[i]);
    if (x.tag == RS_LIST) {
      size_t k;
      for (k = 0; k < x.list->len; k++) rs_list_push(out, x.list->items[k]);
    } else {
      rs_list_push(out, x);
    }
  }
  return rs_list_val(out);
}

static RsValue rs_ext_list_sort_ints_desc(RsValue v) {
  RsList *copy;
  RsList *out;
  size_t i;
  v = rs_deref(v);
  if (v.tag != RS_LIST) rs_throw("list_sort_ints_desc expects a List");
  for (i = 0; i < v.list->len; i++) {
    if (rs_deref(v.list->items[i]).tag != RS_INT) rs_throw("list_sort_ints_desc expects Int elements");
  }
  copy = rs_list_new();
  for (i = 0; i < v.list->len; i++) rs_list_push(copy, v.list->items[i]);
  qsort(copy->items, copy->len, sizeof(RsValue), rs_cmp_qsort);
  out = rs_list_new();
  for (i = copy->len; i > 0; i--) rs_list_push(out, copy->items[i - 1]);
  return rs_list_val(out);
}

static RsValue rs_ext_list_uniq_by(RsValue v, RsValue fn) {
  RsList *out;
  RsValue *keys;
  size_t i;
  v = rs_deref(v);
  fn = rs_deref(fn);
  if (v.tag != RS_LIST) rs_throw("list_uniq_by expects a List");
  if (fn.tag != RS_FUNC) rs_throw("list_uniq_by expects a function");
  out = rs_list_new();
  keys = rs_xmalloc(sizeof(RsValue) * (v.list->len ? v.list->len : 1));
  for (i = 0; i < v.list->len; i++) {
    RsValue key = rs_call1(fn, v.list->items[i]);
    size_t j;
    int seen = 0;
    for (j = 0; j < out->len; j++) if (rs_equal(keys[j], key)) { seen = 1; break; }
    if (!seen) {
      keys[out->len] = key;
      rs_list_push(out, v.list->items[i]);
    }
  }
  rs_free(keys);
  return rs_list_val(out);
}

static RsValue rs_ext_str_from_bytes(RsValue v) {
  RsBuf b;
  size_t i;
  v = rs_deref(v);
  if (v.tag != RS_LIST) rs_throw("str_from_bytes expects a List");
  buf_init(&b);
  for (i = 0; i < v.list->len; i++) {
    RsValue x = rs_deref(v.list->items[i]);
    if (x.tag != RS_INT) rs_throw("str_from_bytes expects Int elements");
    if (x.i < 0 || x.i > 255) rs_throw("str_from_bytes expects values in 0..255");
    buf_putc(&b, (char)(int)x.i);
  }
  return rs_strn(b.data ? b.data : "", b.len);
}

static RsValue rs_bytes_from_str(RsValue v) {
  RsList *out;
  size_t i;
  v = rs_ext_need_str("bytes_from_str", v);
  out = rs_list_new();
  for (i = 0; i < v.slen; i++) rs_list_push(out, rs_int((int64_t)(unsigned char)v.s[i]));
  return rs_list_val(out);
}

static RsValue rs_int_to_digits(RsValue v) {
  RsList *out;
  RsList *rev;
  uint64_t m;
  size_t i;
  v = rs_deref(v);
  if (v.tag != RS_INT) rs_throw("int_to_digits expects an Int");
  m = v.i < 0 ? (uint64_t)(0ULL - (uint64_t)v.i) : (uint64_t)v.i;
  out = rs_list_new();
  if (m == 0) {
    rs_list_push(out, rs_int(0));
    return rs_list_val(out);
  }
  while (m > 0) {
    rs_list_push(out, rs_int((int64_t)(m % 10)));
    m /= 10;
  }
  rev = rs_list_new();
  for (i = out->len; i > 0; i--) rs_list_push(rev, out->items[i - 1]);
  return rs_list_val(rev);
}

static RsValue rs_digits_to_int(RsValue v) {
  int64_t acc = 0;
  size_t i;
  v = rs_deref(v);
  if (v.tag != RS_LIST) rs_throw("digits_to_int expects a List");
  for (i = 0; i < v.list->len; i++) {
    RsValue x = rs_deref(v.list->items[i]);
    if (x.tag != RS_INT) rs_throw("digits_to_int expects Int elements");
    if (x.i < 0 || x.i > 9) rs_throw("digits_to_int expects digit values in 0..9");
    acc = (int64_t)((uint64_t)acc * 10ULL + (uint64_t)x.i);
  }
  return rs_int(acc);
}

static RsValue rs_str_pad_num(RsValue nv, RsValue widthv) {
  int64_t n = rs_ext_need_int("str_pad_num", nv);
  int64_t width = rs_ext_need_int("str_pad_num", widthv);
  int negative = n < 0;
  uint64_t m = negative ? (uint64_t)(0ULL - (uint64_t)n) : (uint64_t)n;
  char body[32];
  int bi = 0;
  int64_t total;
  RsBuf b;
  int64_t k;
  if (m == 0) body[bi++] = '0';
  while (m > 0 && bi < 30) {
    body[bi++] = (char)('0' + (int)(m % 10));
    m /= 10;
  }
  total = (int64_t)bi + (negative ? 1 : 0);
  buf_init(&b);
  if (negative) buf_putc(&b, '-');
  if (width > total) {
    for (k = 0; k < width - total; k++) buf_putc(&b, '0');
  }
  while (bi > 0) buf_putc(&b, body[--bi]);
  return rs_strn(b.data ? b.data : "", b.len);
}

static RsValue rs_builtin_dispatch(int id, int nargs, RsValue *args) {
  const char *name = (id >= 0 && rs_builtin_names[id]) ? rs_builtin_names[id] : "?";
  int i;
  if (strcmp(name, "$write") == 0 || strcmp(name, "puts") == 0 || strcmp(name, "print") == 0)
    return rs_write_vals(args, nargs, 1);
  if (strcmp(name, "write0") == 0) return rs_write_vals(args, nargs, 0);
  if (strcmp(name, "map") == 0) return rs_map_impl(nargs, args);
  if (strcmp(name, "filter") == 0 || strcmp(name, "select") == 0) return rs_filter_impl(nargs, args, 1);
  if (strcmp(name, "reject") == 0) return rs_filter_impl(nargs, args, 0);
  if (strcmp(name, "each") == 0) {
    RsValue fn, coll;
    rs_split_call(nargs, args, &fn, &coll);
    coll = rs_deref(coll);
    if (coll.tag == RS_DICT) {
      size_t j;
      for (j = 0; j < coll.dict->len; j++) (void)rs_call_key_val(fn, coll.dict->items[j].key, coll.dict->items[j].val);
      return coll;
    }
    for (i = 0; i < (int)coll.list->len; i++) (void)rs_call1(fn, coll.list->items[i]);
    return coll;
  }
  if (strcmp(name, "reduce") == 0 || strcmp(name, "foldl") == 0) {
    RsValue fn, acc;
    RsList *list = NULL;
    size_t idx = 0;
    if (nargs == 3) {
      fn = rs_deref(args[0]); acc = args[1]; list = rs_deref(args[2]).list;
    } else if (nargs == 2) {
      RsValue a = rs_deref(args[0]), b = rs_deref(args[1]);
      if (a.tag == RS_LIST) { list = a.list; fn = b; acc = rs_nil(); }
      else { fn = a; list = b.list; acc = rs_nil(); }
      if (list->len == 0) rs_throw("reduce of empty list");
      acc = list->items[0];
      idx = 1;
    } else rs_throw("reduce expects (function, init, list)");
    for (; idx < list->len; idx++) acc = rs_call2(fn, acc, list->items[idx]);
    return acc;
  }
  if (strcmp(name, "head") == 0 || strcmp(name, "first") == 0) return rs_head(rs_first_arg(nargs, args));
  if (strcmp(name, "tail") == 0 || strcmp(name, "rest") == 0) return rs_tail(rs_first_arg(nargs, args));
  if (strcmp(name, "last") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_LIST) { if (!v.list->len) rs_throw("last of empty list"); return v.list->items[v.list->len - 1]; }
    if (v.tag == RS_STR) { if (!v.slen) rs_throw("last of empty string"); return rs_strn(v.s + v.slen - 1, 1); }
    rs_throw("last expects a list");
  }
  if (strcmp(name, "init") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsList *out;
    if (v.tag != RS_LIST) rs_throw("init expects a list");
    if (!v.list->len) rs_throw("init of empty list");
    out = rs_list_new();
    for (i = 0; i < (int)v.list->len - 1; i++) rs_list_push(out, v.list->items[i]);
    return rs_list_val(out);
  }
  if (strcmp(name, "reverse") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_LIST) {
      RsList *out = rs_list_new();
      int j;
      for (j = (int)v.list->len - 1; j >= 0; j--) rs_list_push(out, v.list->items[j]);
      return rs_list_val(out);
    }
    if (v.tag == RS_STR) {
      RsBuf b;
      buf_init(&b);
      for (i = (int)v.slen - 1; i >= 0; i--) buf_putc(&b, v.s[i]);
      return rs_strn(b.data ? b.data : "", b.len);
    }
    rs_throw("reverse expects a list or string");
  }
  if (strcmp(name, "sort") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsList *copy;
    if (v.tag != RS_LIST) rs_throw("sort expects a list");
    copy = rs_to_list_copy(v);
    qsort(copy->items, copy->len, sizeof(RsValue), rs_cmp_qsort);
    return rs_list_val(copy);
  }
  if (strcmp(name, "sort_by") == 0) {
    RsValue fn = rs_deref(rs_arg(nargs, args, 0));
    RsValue coll = rs_deref(rs_arg(nargs, args, 1));
    RsList *xs;
    RsValue *keys;
    size_t j;
    if (coll.tag != RS_LIST) rs_throw("sort_by expects (function, list)");
    xs = coll.list;
    keys = rs_xmalloc(sizeof(RsValue) * (xs->len ? xs->len : 1));
    for (j = 0; j < xs->len; j++) keys[j] = rs_call1(fn, xs->items[j]);
    {
      RsList *out = rs_list_new();
      size_t a, b;
      for (a = 0; a < xs->len; a++) {
        size_t best = a;
        for (b = a + 1; b < xs->len; b++) if (rs_compare(keys[b], keys[best]) < 0) best = b;
        if (best != a) {
          RsValue tv = xs->items[a]; xs->items[a] = xs->items[best]; xs->items[best] = tv;
          tv = keys[a]; keys[a] = keys[best]; keys[best] = tv;
        }
        rs_list_push(out, xs->items[a]);
      }
      rs_free(keys);
      return rs_list_val(out);
    }
  }
  if (strcmp(name, "sum") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    double total = 0;
    int all_int = 1;
    int64_t itotal = 0;
    size_t j;
    if (v.tag != RS_LIST) rs_throw("sum expects a list");
    for (j = 0; j < v.list->len; j++) {
      RsValue x = rs_deref(v.list->items[j]);
      if (x.tag == RS_INT) itotal = (int64_t)((uint64_t)itotal + (uint64_t)x.i);
      else { all_int = 0; total += rs_num_to_double(x, "sum"); }
    }
    if (all_int) return rs_int(itotal);
    return rs_float(total);
  }
  if (strcmp(name, "length") == 0 || strcmp(name, "len") == 0) return rs_int(rs_length(rs_first_arg(nargs, args)));
  if (strcmp(name, "to_s") == 0 || strcmp(name, "str") == 0) return rs_string_of(rs_first_arg(nargs, args));
  if (strcmp(name, "to_i") == 0 || strcmp(name, "int") == 0) return rs_int(rs_to_int64(rs_first_arg(nargs, args)));
  if (strcmp(name, "to_f") == 0 || strcmp(name, "float") == 0) return rs_float(rs_to_double_value(rs_first_arg(nargs, args)));
  if (strcmp(name, "type_of") == 0 || strcmp(name, "type") == 0 || strcmp(name, "class_of") == 0)
    return rs_str(rs_type_name(rs_deref(rs_first_arg(nargs, args))));
  if (strcmp(name, "abs") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_INT) return rs_int(v.i == INT64_MIN ? INT64_MIN : (v.i < 0 ? -v.i : v.i));
    if (v.tag == RS_FLOAT) return rs_float(fabs(v.f));
    rs_throw("abs expects a number");
  }
  if (strcmp(name, "min2") == 0 || strcmp(name, "max2") == 0) {
    RsValue a = rs_arg(nargs, args, 0), b = rs_arg(nargs, args, 1);
    int c = rs_compare(a, b);
    if (strcmp(name, "min2") == 0) return c <= 0 ? a : b;
    return c >= 0 ? a : b;
  }
  if (strcmp(name, "sqrt") == 0) return rs_float(sqrt(rs_num_to_double(rs_first_arg(nargs, args), "sqrt")));
  if (strcmp(name, "floor") == 0) return rs_int((int64_t)floor(rs_num_to_double(rs_first_arg(nargs, args), "floor")));
  if (strcmp(name, "ceil") == 0) return rs_int((int64_t)ceil(rs_num_to_double(rs_first_arg(nargs, args), "ceil")));
  if (strcmp(name, "round") == 0) return rs_int(rs_to_int64(rs_first_arg(nargs, args)));
  if (strcmp(name, "gcd") == 0) {
    int64_t a = llabs(rs_to_int64(rs_arg(nargs, args, 0)));
    int64_t b = llabs(rs_to_int64(rs_arg(nargs, args, 1)));
    while (b) { int64_t t = a % b; a = b; b = t; }
    return rs_int(a);
  }
  if (strcmp(name, "clamp") == 0) {
    RsValue x = rs_arg(nargs, args, 0), lo = rs_arg(nargs, args, 1), hi = rs_arg(nargs, args, 2);
    if (rs_compare(x, lo) < 0) return lo;
    if (rs_compare(x, hi) > 0) return hi;
    return x;
  }
  if (strcmp(name, "gets") == 0 || strcmp(name, "read_line") == 0) {
    char buf[8192];
    fflush(stdout);
    if (!fgets(buf, sizeof(buf), stdin)) return rs_nil();
    size_t len = strlen(buf);
    while (len && (buf[len - 1] == '\n' || buf[len - 1] == '\r')) buf[--len] = '\0';
    return rs_strn(buf, len);
  }
  if (strcmp(name, "read_all") == 0) {
    size_t len = 0;
    char *all = rs_read_all_stdin(&len);
    RsValue v = rs_strn(all, len);
    rs_free(all);
    return v;
  }
  if (strcmp(name, "rand") == 0) {
    uint64_t r = rs_next_rand();
    double d = (double)((r >> 11) & 9007199254740991ULL) / 9007199254740992.0;
    if (r >> 63) d = 1.0 - d;
    return rs_float(d);
  }
  if (strcmp(name, "rand_int") == 0) {
    int64_t n = rs_to_int64(rs_first_arg(nargs, args));
    if (n <= 0) return rs_int(0);
    return rs_int((int64_t)(rs_next_rand() % (uint64_t)n));
  }
  if (strcmp(name, "srand") == 0) {
    if (nargs >= 1) rs_rand_state = (uint64_t)rs_to_int64(args[0]);
    else rs_rand_state = (uint64_t)rs_now_ms() * 2862933555777941757ULL + 3037000493ULL;
    return rs_nil();
  }
  if (strcmp(name, "exit") == 0) {
    fflush(stdout);
    if (nargs >= 1) exit((int)rs_to_int64(args[0]));
    exit(0);
  }
  if (strcmp(name, "error") == 0 || strcmp(name, "raise") == 0 || strcmp(name, "panic") == 0) {
    if (nargs >= 1) { char *s = rs_to_cstr(args[0], 0); rs_throw_value(rs_str(s)); }
    rs_throw("error");
  }
  if (strcmp(name, "now_ms") == 0 || strcmp(name, "time_ms") == 0) return rs_int(rs_now_ms());
  if (strcmp(name, "sleep_ms") == 0) { rs_sleep_ms(rs_to_int64(rs_first_arg(nargs, args))); return rs_nil(); }
  if (strcmp(name, "join") == 0) {
    RsValue sep, coll;
    RsBuf b;
    size_t j;
    if (nargs == 1) { sep = rs_str(""); coll = rs_deref(args[0]); }
    else if (rs_deref(args[0]).tag == RS_LIST) { coll = rs_deref(args[0]); sep = rs_deref(args[1]); }
    else { sep = rs_deref(args[0]); coll = rs_deref(args[1]); }
    if (coll.tag != RS_LIST) rs_throw("join expects a list");
    buf_init(&b);
    for (j = 0; j < coll.list->len; j++) {
      char *piece;
      if (j) buf_write(&b, sep.s, sep.slen);
      piece = rs_to_cstr(coll.list->items[j], 0);
      buf_puts(&b, piece);
      rs_free(piece);
    }
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "split") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (nargs == 1) {
      RsList *words_list = rs_list_new();
      size_t start = 0, k;
      for (k = 0; k <= v.slen; k++) {
        if (k == v.slen || isspace((unsigned char)v.s[k])) {
          if (k > start) rs_list_push(words_list, rs_strn(v.s + start, k - start));
          start = k + 1;
        }
      }
      return rs_list_val(words_list);
    }
    {
      RsValue sep = rs_deref(args[0]);
      RsValue strv = rs_deref(args[1]);
      if (sep.tag == RS_STR && strv.tag == RS_STR) return rs_list_val(rs_split_list(strv, sep.s, sep.slen));
      if (sep.tag == RS_STR && v.tag == RS_STR) return rs_list_val(rs_split_list(v, sep.s, sep.slen));
      rs_throw("split expects (separator, string)");
    }
  }
  if (strcmp(name, "upcase") == 0) return rs_string_map(rs_first_arg(nargs, args), 0);
  if (strcmp(name, "downcase") == 0) return rs_string_map(rs_first_arg(nargs, args), 1);
  if (strcmp(name, "strip") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    size_t n = 0;
    char *t = rs_trim_ws(v.s, v.slen, &n);
    RsValue out = rs_strn(t, n);
    rs_free(t);
    return out;
  }
  if (strcmp(name, "env") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    char *val = getenv(v.s);
    return val ? rs_str(val) : rs_nil();
  }
  if (strcmp(name, "zip") == 0) {
    RsValue a = rs_deref(rs_arg(nargs, args, 0));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    RsList *out = rs_list_new();
    size_t j, lim = a.list->len < b.list->len ? a.list->len : b.list->len;
    for (j = 0; j < lim; j++) {
      RsList *pair = rs_list_new();
      rs_list_push(pair, a.list->items[j]);
      rs_list_push(pair, b.list->items[j]);
      rs_list_push(out, rs_list_val(pair));
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "flatten") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsList *out = rs_list_new();
    if (v.tag != RS_LIST) rs_throw("flatten expects a list");
    rs_flatten_into(out, v);
    return rs_list_val(out);
  }
  if (strcmp(name, "range_list") == 0) {
    if (nargs == 1) return rs_range(1, rs_int(0), args[0]);
    return rs_range(1, args[0], args[1]);
  }
  if (strcmp(name, "is_nil") == 0) return rs_bool(rs_deref(rs_first_arg(nargs, args)).tag == RS_NIL);
  if (strcmp(name, "replace") == 0) {
    RsValue s = rs_deref(rs_arg(nargs, args, 0));
    RsValue o = rs_deref(rs_arg(nargs, args, 1));
    RsValue nw = rs_deref(rs_arg(nargs, args, 2));
    return rs_replace_str(s, o.s, o.slen, nw.s, nw.slen);
  }
  if (strcmp(name, "substring") == 0) {
    RsValue s = rs_deref(rs_arg(nargs, args, 0));
    int64_t start = rs_to_int64(rs_arg(nargs, args, 1));
    int64_t n = (int64_t)s.slen;
    if (start < 0) start = 0;
    if (start > n) start = n;
    if (nargs >= 3) {
      int64_t len = rs_to_int64(args[2]);
      if (len < 0) len = 0;
      if (start + len > n) len = n - start;
      return rs_strn(s.s + start, (size_t)len);
    }
    return rs_strn(s.s + start, (size_t)(n - start));
  }
  if (strcmp(name, "index_of") == 0) {
    RsValue a = rs_deref(rs_arg(nargs, args, 0));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    if (a.tag == RS_STR && b.tag == RS_STR) return rs_int(rs_find_substr(a.s, a.slen, b.s, b.slen));
    if (a.tag == RS_LIST) {
      size_t j;
      for (j = 0; j < a.list->len; j++) if (rs_equal(a.list->items[j], b)) return rs_int((int64_t)j);
      return rs_int(-1);
    }
    rs_throw("index_of expects (string, substring) or (list, value)");
  }
  if (strcmp(name, "take") == 0 || strcmp(name, "drop") == 0) {
    int is_take = strcmp(name, "take") == 0;
    RsValue coll, cnt;
    RsList *out;
    size_t j, cnt_ll;
    if (rs_deref(args[0]).tag == RS_INT || rs_deref(args[0]).tag == RS_FLOAT) { cnt = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); cnt = args[1]; }
    cnt_ll = (size_t)(rs_to_int64(cnt) < 0 ? 0 : rs_to_int64(cnt));
    if (coll.tag == RS_STR) {
      if (is_take) {
        if (cnt_ll > coll.slen) cnt_ll = coll.slen;
        return rs_strn(coll.s, cnt_ll);
      }
      if (cnt_ll > coll.slen) cnt_ll = coll.slen;
      return rs_strn(coll.s + cnt_ll, coll.slen - cnt_ll);
    }
    if (coll.tag != RS_LIST) rs_throw("take/drop expects a list or string");
    out = rs_list_new();
    if (is_take) { if (cnt_ll > coll.list->len) cnt_ll = coll.list->len; }
    for (j = 0; j < coll.list->len; j++) {
      if (is_take) { if (j < cnt_ll) rs_list_push(out, coll.list->items[j]); }
      else if (j >= cnt_ll) rs_list_push(out, coll.list->items[j]);
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "any") == 0 || strcmp(name, "all") == 0) {
    RsValue fn, coll;
    int want_all = strcmp(name, "all") == 0;
    size_t j;
    rs_split_call(nargs, args, &fn, &coll);
    coll = rs_deref(coll);
    if (coll.list->len == 0) return rs_bool(want_all ? 1 : 0);
    for (j = 0; j < coll.list->len; j++) {
      int t = rs_truthy(rs_call1(fn, coll.list->items[j]));
      if (want_all && !t) return rs_bool(0);
      if (!want_all && t) return rs_bool(1);
    }
    return rs_bool(want_all ? 1 : 0);
  }
  if (strcmp(name, "min_list") == 0 || strcmp(name, "max_list") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsValue best;
    size_t j;
    if (v.tag != RS_LIST || v.list->len == 0) rs_throw("min/max of empty list");
    best = v.list->items[0];
    for (j = 1; j < v.list->len; j++) {
      int c = rs_compare(v.list->items[j], best);
      if (strcmp(name, "min_list") == 0 ? c < 0 : c > 0) best = v.list->items[j];
    }
    return best;
  }
  if (strcmp(name, "merge") == 0) {
    RsValue a = rs_deref(rs_arg(nargs, args, 0));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    RsDict *out = rs_dict_new();
    size_t j;
    if (a.tag != RS_DICT || b.tag != RS_DICT) rs_throw("merge expects two dicts");
    for (j = 0; j < a.dict->len; j++) rs_dict_set(out, a.dict->items[j].key, a.dict->items[j].val);
    for (j = 0; j < b.dict->len; j++) rs_dict_set(out, b.dict->items[j].key, b.dict->items[j].val);
    return rs_dict_val(out);
  }
  if (strcmp(name, "assert") == 0) {
    if (!rs_truthy(rs_first_arg(nargs, args))) {
      if (nargs >= 2) { char *s = rs_to_cstr(args[1], 0); rs_throw(s); }
      rs_throw("assertion failed");
    }
    return rs_nil();
  }
  if (strcmp(name, "ref") == 0) {
    RsCell *cell = rs_cell_new(rs_first_arg(nargs, args));
    return rs_cell_value(cell);
  }
  if (strcmp(name, "deref") == 0) return rs_deref(rs_first_arg(nargs, args));
  if (strcmp(name, "set_ref") == 0) {
    RsValue r = rs_arg(nargs, args, 0);
    RsValue v = rs_arg(nargs, args, 1);
    if (r.tag != RS_CELL) rs_throw("set_ref expects a ref");
    r.cell->value = v;
    return v;
  }
  if (strcmp(name, "try") == 0) {
    rs_require_args(name, nargs, 2);
    return rs_try_impl(args[0], args[1]);
  }
  if (strcmp(name, "to_a") == 0 || strcmp(name, "entries") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_DICT) {
      RsList *out = rs_list_new();
      size_t j;
      for (j = 0; j < v.dict->len; j++) {
        RsList *pair = rs_list_new();
        rs_list_push(pair, v.dict->items[j].key);
        rs_list_push(pair, v.dict->items[j].val);
        rs_list_push(out, rs_list_val(pair));
      }
      return rs_list_val(out);
    }
    if (v.tag == RS_LIST) return v;
    {
      RsList *out = rs_list_new();
      rs_list_push(out, v);
      return rs_list_val(out);
    }
  }
  if (strcmp(name, "dict_from") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsDict *out = rs_dict_new();
    size_t j;
    if (v.tag != RS_LIST) rs_throw("dict_from expects a list of pairs");
    for (j = 0; j < v.list->len; j++) {
      RsValue pair = rs_deref(v.list->items[j]);
      if (pair.tag == RS_LIST && pair.list->len >= 2)
        rs_dict_set(out, pair.list->items[0], pair.list->items[1]);
    }
    return rs_dict_val(out);
  }
  if (strcmp(name, "to_h") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_DICT) return v;
    if (v.tag == RS_LIST) return rs_builtin_by_name("dict_from", 1, args);
    rs_throw("to_h expects a list of pairs");
  }
  if (strcmp(name, "uring_available") == 0) return rs_bool(0);
  if (strcmp(name, "sha256") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    unsigned char digest[32];
    char hex[65];
    int k;
    const char *digits = "0123456789abcdef";
    rs_sha256((const unsigned char *)v.s, v.slen, digest);
    for (k = 0; k < 32; k++) { hex[k * 2] = digits[digest[k] >> 4]; hex[k * 2 + 1] = digits[digest[k] & 15]; }
    hex[64] = '\0';
    return rs_str(hex);
  }
  if (strcmp(name, "base64_encode") == 0 || strcmp(name, "base64_decode") == 0) {
    static const char tbl[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsBuf b;
    buf_init(&b);
    if (strcmp(name, "base64_encode") == 0) {
      size_t k = 0;
      while (k < v.slen) {
        int a = (unsigned char)v.s[k];
        int b1 = (k + 1 < v.slen) ? (unsigned char)v.s[k + 1] : 0;
        int c1 = (k + 2 < v.slen) ? (unsigned char)v.s[k + 2] : 0;
        buf_putc(&b, tbl[a >> 2]);
        buf_putc(&b, tbl[((a & 3) << 4) | (b1 >> 4)]);
        buf_putc(&b, (k + 1 < v.slen) ? tbl[((b1 & 15) << 2) | (c1 >> 6)] : '=');
        buf_putc(&b, (k + 2 < v.slen) ? tbl[c1 & 63] : '=');
        k += 3;
      }
    } else {
      int vals[4];
      size_t k = 0;
      while (k < v.slen) {
        int cnt = 0, q;
        for (q = 0; q < 4 && k < v.slen; q++, k++) {
          char ch = v.s[k];
          const char *found = strchr(tbl, ch);
          vals[q] = found ? (int)(found - tbl) : 0;
          if (ch != '=') cnt++;
        }
        if (cnt >= 2) buf_putc(&b, (char)((vals[0] << 2) | (vals[1] >> 4)));
        if (cnt >= 3) buf_putc(&b, (char)(((vals[1] & 15) << 4) | (vals[2] >> 2)));
        if (cnt >= 4) buf_putc(&b, (char)(((vals[2] & 3) << 6) | vals[3]));
        if (k >= v.slen) break;
      }
    }
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "random_bytes") == 0) {
    int n = (int)rs_to_int64(rs_first_arg(nargs, args));
    unsigned char *buf = rs_xmalloc(n > 0 ? (size_t)n : 1);
    RsValue out;
    if (n > 0) rs_random_bytes(buf, n);
    out = rs_strn((const char *)buf, n > 0 ? (size_t)n : 0);
    rs_free(buf);
    return out;
  }
  if (strcmp(name, "sqlite_open") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    return rs_sqlite_open(v.s);
  }
  if (strcmp(name, "sqlite_exec") == 0) {
    RsValue h = rs_arg(nargs, args, 0);
    RsValue q = rs_deref(rs_arg(nargs, args, 1));
    return rs_sqlite_exec(h, q.s);
  }
  if (strcmp(name, "sqlite_query") == 0) {
    RsValue h = rs_arg(nargs, args, 0);
    RsValue q = rs_deref(rs_arg(nargs, args, 1));
    return rs_sqlite_query(h, q.s);
  }
  if (strcmp(name, "sqlite_close") == 0) { rs_sqlite_close(rs_arg(nargs, args, 0)); return rs_nil(); }
  if (strcmp(name, "step") == 0) {
    RsValue coll, cntv;
    RsList *out;
    size_t j;
    int64_t stepv;
    if (rs_deref(args[0]).tag == RS_INT || rs_deref(args[0]).tag == RS_FLOAT) { cntv = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); cntv = args[1]; }
    stepv = rs_to_int64(cntv);
    if (stepv <= 0) return coll;
    out = rs_list_new();
    for (j = 0; j < (size_t)coll.list->len; j += (size_t)stepv) rs_list_push(out, coll.list->items[j]);
    return rs_list_val(out);
  }
  if (strcmp(name, "each_with_index") == 0) {
    RsValue fn, coll;
    size_t j;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    for (j = 0; j < coll.list->len; j++) (void)rs_call2(fn, coll.list->items[j], rs_int((int64_t)j));
    return coll;
  }
  if (strcmp(name, "min_by") == 0 || strcmp(name, "max_by") == 0) {
    RsValue fn, coll;
    RsValue best, best_key;
    size_t j;
    int want_min = strcmp(name, "min_by") == 0;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    if (coll.tag != RS_LIST || coll.list->len == 0) rs_throw("min_by/max_by of empty list");
    best = coll.list->items[0];
    best_key = rs_call1(fn, best);
    for (j = 1; j < coll.list->len; j++) {
      RsValue k = rs_call1(fn, coll.list->items[j]);
      int c = rs_compare(k, best_key);
      if (want_min ? c < 0 : c > 0) { best = coll.list->items[j]; best_key = k; }
    }
    return best;
  }
  if (strcmp(name, "spawn") == 0) {
    RsValue fn = rs_first_arg(nargs, args);
    ThreadJob *job = rs_xmalloc(sizeof(ThreadJob));
    memset(job, 0, sizeof(*job));
    job->fn = fn;
    job->result = rs_nil();
    rs_mutex_init_job(job);
#ifdef _WIN32
    job->thread = CreateThread(NULL, 0, rs_thread_entry, job, 0, NULL);
    if (!job->thread) rs_throw("cannot spawn thread");
#else
    if (pthread_create(&job->thread, NULL, rs_thread_entry, job) != 0) rs_throw("cannot spawn thread");
#endif
    if (rs_thread_count >= 1024) rs_throw("too many threads");
    rs_thread_jobs[rs_thread_count] = job;
    rs_thread_count++;
    return rs_int((int64_t)rs_thread_count);
  }
  if (strcmp(name, "await") == 0) {
    int64_t h = rs_to_int64(rs_first_arg(nargs, args));
    ThreadJob *job;
    if (h < 1 || h > (int64_t)rs_thread_count) rs_throw("invalid thread handle");
    job = rs_thread_jobs[h - 1];
    rs_mutex_lock_job(job);
    while (!job->done) {
#ifdef _WIN32
      SleepConditionVariableSRW(&job->cv, &job->mu, INFINITE, 0);
#else
      pthread_cond_wait(&job->cv, &job->mu);
#endif
    }
    rs_mutex_unlock_job(job);
#ifdef _WIN32
    CloseHandle(job->thread);
#else
    pthread_join(job->thread, NULL);
#endif
    return job->result;
  }
  if (strcmp(name, "channel") == 0) {
    RsChannel *ch = rs_channel_new();
    if (rs_channel_count >= 1024) rs_throw("too many channels");
    rs_channels[rs_channel_count] = ch;
    rs_channel_count++;
    return rs_int((int64_t)rs_channel_count);
  }
  if (strcmp(name, "send") == 0) {
    int64_t h = rs_to_int64(rs_arg(nargs, args, 0));
    if (h < 1 || h > (int64_t)rs_channel_count) rs_throw("invalid channel handle");
    rs_channel_send(rs_channels[h - 1], rs_arg(nargs, args, 1));
    return rs_arg(nargs, args, 1);
  }
  if (strcmp(name, "recv") == 0) {
    int64_t h = rs_to_int64(rs_first_arg(nargs, args));
    if (h < 1 || h > (int64_t)rs_channel_count) rs_throw("invalid channel handle");
    return rs_channel_recv(rs_channels[h - 1]);
  }
  if (strcmp(name, "marshal") == 0) {
    RsBuf b;
    buf_init(&b);
    marshal_put(&b, rs_first_arg(nargs, args), 0);
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "unmarshal") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsCursor c;
    c.data = (const uint8_t *)v.s;
    c.len = v.slen;
    c.pos = 0;
    return unmarshal_get(&c, 0);
  }
  if (strcmp(name, "remote_eval") == 0) {
    RsValue host = rs_deref(rs_arg(nargs, args, 0));
    RsValue portv = rs_arg(nargs, args, 1);
    RsValue src = rs_deref(rs_arg(nargs, args, 2));
    return rs_remote_eval_impl(host.s, (int)rs_to_int64(portv), src.s);
  }
  if (strcmp(name, "sort_by") == 0) {
    RsValue fn, coll;
    RsList *xs;
    RsValue *keys;
    size_t j;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    if (coll.tag != RS_LIST) rs_throw("sort_by expects a list");
    xs = coll.list;
    keys = rs_xmalloc(sizeof(RsValue) * (xs->len ? xs->len : 1));
    for (j = 0; j < xs->len; j++) keys[j] = rs_call1(fn, xs->items[j]);
    {
      RsList *out = rs_list_new();
      size_t a, b;
      for (a = 0; a < xs->len; a++) {
        size_t best = a;
        for (b = a + 1; b < xs->len; b++) if (rs_compare(keys[b], keys[best]) < 0) best = b;
        if (best != a) {
          RsValue tv = xs->items[a]; xs->items[a] = xs->items[best]; xs->items[best] = tv;
          tv = keys[a]; keys[a] = keys[best]; keys[best] = tv;
        }
        rs_list_push(out, xs->items[a]);
      }
      rs_free(keys);
      return rs_list_val(out);
    }
  }
  if (strcmp(name, "group_by") == 0) {
    RsValue fn, coll;
    RsDict *out = rs_dict_new();
    size_t j;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    for (j = 0; j < coll.list->len; j++) {
      RsValue k = rs_call1(fn, coll.list->items[j]);
      RsValue bucket;
      if (!rs_dict_get(out, k, &bucket)) {
        RsList *l = rs_list_new();
        rs_list_push(l, coll.list->items[j]);
        rs_dict_set(out, k, rs_list_val(l));
      } else {
        rs_list_push(bucket.list, coll.list->items[j]);
      }
    }
    return rs_dict_val(out);
  }
  if (strcmp(name, "chunk") == 0) {
    RsValue coll;
    int64_t n;
    RsList *out;
    size_t start;
    if (rs_deref(args[0]).tag == RS_INT || rs_deref(args[0]).tag == RS_FLOAT) { n = rs_to_int64(args[0]); coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); n = rs_to_int64(args[1]); }
    if (n <= 0) rs_throw("chunk expects a positive size");
    out = rs_list_new();
    for (start = 0; start < coll.list->len; start += (size_t)n) {
      RsList *chunk_list = rs_list_new();
      size_t j;
      for (j = start; j < coll.list->len && (int64_t)(j - start) < n; j++) rs_list_push(chunk_list, coll.list->items[j]);
      rs_list_push(out, rs_list_val(chunk_list));
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "window") == 0) {
    int64_t n = rs_to_int64(rs_arg(nargs, args, 0));
    RsValue coll = rs_deref(rs_arg(nargs, args, 1));
    RsList *out;
    size_t start;
    if (n <= 0) rs_throw("window expects a positive size");
    out = rs_list_new();
    if ((size_t)n <= coll.list->len) {
      for (start = 0; start + (size_t)n <= coll.list->len; start++) {
        RsList *win = rs_list_new();
        int64_t j;
        for (j = 0; j < n; j++) rs_list_push(win, coll.list->items[start + (size_t)j]);
        rs_list_push(out, rs_list_val(win));
      }
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "uniq") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsList *out = rs_list_new();
    size_t a, b;
    for (a = 0; a < v.list->len; a++) {
      int seen = 0;
      for (b = 0; b < a; b++) if (rs_equal(v.list->items[a], v.list->items[b])) seen = 1;
      if (!seen) rs_list_push(out, v.list->items[a]);
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "count") == 0) {
    RsValue coll = rs_deref(args[0]);
    RsValue needle = rs_deref(args[1]);
    size_t j;
    int64_t total = 0;
    if (coll.tag != RS_LIST) rs_throw("count expects (list, value)");
    for (j = 0; j < coll.list->len; j++) if (rs_equal(coll.list->items[j], needle)) total++;
    return rs_int(total);
  }
  if (strcmp(name, "zip_with") == 0) {
    RsValue fn = rs_deref(args[0]);
    RsValue a = rs_deref(args[1]);
    RsValue b = rs_deref(args[2]);
    RsList *out = rs_list_new();
    size_t j, lim = a.list->len < b.list->len ? a.list->len : b.list->len;
    for (j = 0; j < lim; j++) rs_list_push(out, rs_call2(fn, a.list->items[j], b.list->items[j]));
    return rs_list_val(out);
  }
  if (strcmp(name, "flat_map") == 0) {
    RsValue fn, coll;
    RsList *out = rs_list_new();
    size_t j;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    for (j = 0; j < coll.list->len; j++) {
      RsValue r = rs_deref(rs_call1(fn, coll.list->items[j]));
      if (r.tag == RS_LIST) {
        size_t k;
        for (k = 0; k < r.list->len; k++) rs_list_push(out, r.list->items[k]);
      } else rs_list_push(out, r);
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "partition") == 0) {
    RsValue fn, coll;
    RsList *yes = rs_list_new();
    RsList *no = rs_list_new();
    RsList *out = rs_list_new();
    size_t j;
    if (rs_deref(args[0]).tag == RS_FUNC) { fn = args[0]; coll = rs_deref(args[1]); }
    else { coll = rs_deref(args[0]); fn = args[1]; }
    for (j = 0; j < coll.list->len; j++) {
      if (rs_truthy(rs_call1(fn, coll.list->items[j]))) rs_list_push(yes, coll.list->items[j]);
      else rs_list_push(no, coll.list->items[j]);
    }
    rs_list_push(out, rs_list_val(yes));
    rs_list_push(out, rs_list_val(no));
    return rs_list_val(out);
  }
  if (strcmp(name, "read_file") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    FILE *f = fopen(path.s, "rb");
    RsBuf b;
    char chunk[4096];
    size_t n;
    if (!f) rs_throw("cannot read file");
    buf_init(&b);
    while ((n = fread(chunk, 1, sizeof(chunk), f)) > 0) buf_write(&b, chunk, n);
    fclose(f);
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "write_file") == 0 || strcmp(name, "append_file") == 0) {
    RsValue path = rs_deref(rs_arg(nargs, args, 0));
    RsValue content = rs_deref(rs_arg(nargs, args, 1));
    FILE *f = fopen(path.s, strcmp(name, "write_file") == 0 ? "wb" : "ab");
    if (!f) rs_throw("cannot write file");
    fwrite(content.s, 1, content.slen, f);
    fclose(f);
    return rs_nil();
  }
  if (strcmp(name, "file_exists") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    FILE *f = fopen(path.s, "rb");
    if (f) { fclose(f); return rs_bool(1); }
    return rs_bool(0);
  }
  if (strcmp(name, "system") == 0) {
    RsValue cmd = rs_deref(rs_first_arg(nargs, args));
    int rc;
    fflush(stdout);
    rc = system(cmd.s);
    if (rc == -1) return rs_int(-1);
#ifdef _WIN32
    return rs_int(rc);
#else
    if (WIFEXITED(rc)) return rs_int(WEXITSTATUS(rc));
    return rs_int(rc);
#endif
  }
  if (strcmp(name, "capture") == 0) {
    RsValue cmd = rs_deref(rs_first_arg(nargs, args));
    RsBuf b;
    char chunk[4096];
    size_t n;
    FILE *pipe;
    buf_init(&b);
    fflush(stdout);
#ifdef _WIN32
    pipe = _popen(cmd.s, "r");
#else
    pipe = popen(cmd.s, "r");
#endif
    if (!pipe) rs_throw("cannot run command");
    while ((n = fread(chunk, 1, sizeof(chunk), pipe)) > 0) buf_write(&b, chunk, n);
#ifdef _WIN32
    _pclose(pipe);
#else
    pclose(pipe);
#endif
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "http_get") == 0) {
    RsValue url = rs_deref(rs_first_arg(nargs, args));
    return rs_http_request("GET", url.s, "", NULL);
  }
  if (strcmp(name, "http_post") == 0) {
    RsValue url = rs_deref(rs_arg(nargs, args, 0));
    RsValue body = rs_deref(rs_arg(nargs, args, 1));
    RsDict *hdrs = rs_dict_new();
    rs_dict_set(hdrs, rs_str("Content-Type"), rs_str("text/plain"));
    return rs_http_request("POST", url.s, body.s, hdrs);
  }
  if (strcmp(name, "http_request") == 0) {
    RsValue meth = rs_deref(rs_arg(nargs, args, 0));
    RsValue url = rs_deref(rs_arg(nargs, args, 1));
    RsValue body = rs_deref(rs_arg(nargs, args, 2));
    RsValue hdrs = rs_deref(rs_arg(nargs, args, 3));
    return rs_http_request(meth.s, url.s, body.s, hdrs.tag == RS_DICT ? hdrs.dict : NULL);
  }

  if (strcmp(name, "&") == 0) {
    RsValue a = rs_deref(rs_first_arg(nargs, args));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    if (a.tag != RS_INT || b.tag != RS_INT) rs_throw("undefined & for non-int");
    return rs_int(a.i & b.i);
  }
  if (strcmp(name, "^") == 0) {
    RsValue a = rs_deref(rs_first_arg(nargs, args));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    if (a.tag != RS_INT || b.tag != RS_INT) rs_throw("undefined ^ for non-int");
    return rs_int(a.i ^ b.i);
  }
  if (strcmp(name, ">>") == 0) {
    RsValue a = rs_deref(rs_first_arg(nargs, args));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    int64_t sh;
    if (a.tag != RS_INT || b.tag != RS_INT) rs_throw("undefined >> for non-int");
    sh = b.i < 0 ? 0 : (b.i > 63 ? 63 : b.i);
    return rs_int(a.i >> sh);
  }
  if (strcmp(name, "bnot") == 0) {
    RsValue a = rs_deref(rs_first_arg(nargs, args));
    if (a.tag != RS_INT) rs_throw("undefined ~ for non-int");
    return rs_int(~a.i);
  }
  if (strcmp(name, "items") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    RsList *out;
    size_t k;
    if (v.tag == RS_LIST) return v;
    out = rs_list_new();
    if (v.tag == RS_STR || v.tag == RS_SYM) {
      for (k = 0; k < v.slen; k++) rs_list_push(out, rs_strn(v.s + k, 1));
      return rs_list_val(out);
    }
    if (v.tag == RS_DICT) {
      for (k = 0; k < v.dict->len; k++) {
        RsList *pair = rs_list_new();
        rs_list_push(pair, v.dict->items[k].key);
        rs_list_push(pair, v.dict->items[k].val);
        rs_list_push(out, rs_list_val(pair));
      }
      return rs_list_val(out);
    }
    if (v.tag == RS_NIL) return rs_list_val(out);
    rs_list_push(out, v);
    return rs_list_val(out);
  }
  if (strcmp(name, "slice") == 0) {
    RsValue coll = rs_deref(rs_first_arg(nargs, args));
    int64_t lo = rs_to_int64(rs_arg(nargs, args, 1));
    int64_t hi = rs_to_int64(rs_arg(nargs, args, 2));
    size_t len = rs_length(coll);
    RsList *out;
    int64_t k;
    if (lo < 0) lo = 0;
    if (lo > (int64_t)len) lo = (int64_t)len;
    if (hi < 0) hi = (int64_t)len - 1;
    if (hi > (int64_t)len - 1) hi = (int64_t)len - 1;
    if (coll.tag == RS_LIST) {
      out = rs_list_new();
      for (k = lo; k <= hi; k++) rs_list_push(out, coll.list->items[k]);
      return rs_list_val(out);
    }
    if (coll.tag == RS_STR || coll.tag == RS_SYM) {
      if (hi < lo) return rs_str("");
      return rs_strn(coll.s + lo, (size_t)(hi - lo + 1));
    }
    if (coll.tag == RS_NIL) return rs_str("");
    rs_throw("slice expects a list or string");
    return rs_nil();
  }
  if (strcmp(name, "sprintf") == 0) {
    RsValue fmtv = rs_deref(rs_first_arg(nargs, args));
    RsBuf b;
    size_t fi = 0;
    int ai = 1;
    char tmp[512];
    if (fmtv.tag != RS_STR && fmtv.tag != RS_SYM) rs_throw("sprintf expects a format string");
    buf_init(&b);
    while (fi < fmtv.slen) {
      char c = fmtv.s[fi];
      if (c != '%') {
        buf_putc(&b, c);
        fi++;
        continue;
      }
      fi++;
      if (fi < fmtv.slen && fmtv.s[fi] == '%') {
        buf_putc(&b, '%');
        fi++;
        continue;
      }
      {
        char flags[8];
        int nflags = 0;
        char width[16];
        int nwidth = 0;
        int has_prec = 0;
        char prec[16];
        int nprec = 0;
        char spec = 0;
        size_t wrote;
        char cfmt[48];
        while (fi < fmtv.slen && (fmtv.s[fi] == '-' || fmtv.s[fi] == '0') && nflags < 7) flags[nflags++] = fmtv.s[fi++];
        while (fi < fmtv.slen && fmtv.s[fi] >= '0' && fmtv.s[fi] <= '9' && nwidth < 15) width[nwidth++] = fmtv.s[fi++];
        if (fi < fmtv.slen && fmtv.s[fi] == '.') {
          has_prec = 1;
          fi++;
          while (fi < fmtv.slen && fmtv.s[fi] >= '0' && fmtv.s[fi] <= '9' && nprec < 15) prec[nprec++] = fmtv.s[fi++];
        }
        if (fi < fmtv.slen) spec = fmtv.s[fi++];
        flags[nflags] = 0;
        width[nwidth] = 0;
        prec[nprec] = 0;
        if (spec == 's') {
          RsValue v = rs_deref(rs_arg(nargs, args, ai));
          char *sv = rs_to_cstr(v, 0);
          snprintf(cfmt, sizeof(cfmt), "%%%s%ss", flags, width);
          wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, sv);
          rs_free(sv);
          ai++;
        } else if (spec == 'd' || spec == 'i' || spec == 'u') {
          int64_t iv = rs_to_int64(rs_arg(nargs, args, ai));
          snprintf(cfmt, sizeof(cfmt), "%%%s%s%s%sll%c", flags, width, has_prec ? "." : "", has_prec ? prec : "", spec);
          wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, iv);
          ai++;
        } else if (spec == 'x' || spec == 'X' || spec == 'o') {
          int64_t iv = rs_to_int64(rs_arg(nargs, args, ai));
          snprintf(cfmt, sizeof(cfmt), "%%%s%sll%c", flags, width, spec);
          wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, iv);
          ai++;
        } else if (spec == 'f' || spec == 'F') {
          double dv = rs_to_double_value(rs_arg(nargs, args, ai));
          int pnum = has_prec ? (nprec ? atoi(prec) : 0) : 6;
          if (fabs(dv) >= 9.0e17 || pnum > 17) {
            snprintf(cfmt, sizeof(cfmt), "%%%s%s.%s%c", flags, width, has_prec ? (nprec ? prec : "6") : "6", spec);
            wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, dv);
            buf_write(&b, tmp, wrote > sizeof(tmp) ? sizeof(tmp) : wrote);
            ai++;
            continue;
          }
          int64_t p10 = 1;
          int pk;
          int64_t r, ar, ip, fp;
          char out[96];
          int oi = 0;
          for (pk = 0; pk < pnum && pk < 18; pk++) p10 *= 10;
          r = (int64_t)nearbyint(dv * (double)p10);
          ar = r < 0 ? -r : r;
          ip = ar / p10;
          fp = ar % p10;
          if (r < 0 || (r == 0 && signbit(dv))) out[oi++] = '-';
          {
            char tmpn[32];
            int tn = 0;
            int64_t iv = ip;
            if (iv == 0) tmpn[tn++] = '0';
            while (iv > 0 && tn < 30) { tmpn[tn++] = (char)('0' + (int)(iv % 10)); iv /= 10; }
            while (tn > 0) out[oi++] = tmpn[--tn];
          }
          if (pnum > 0) {
            out[oi++] = '.';
            {
              char tmpf[40];
              int tf = 0;
              int64_t fv = fp;
              if (fv == 0) tmpf[tf++] = '0';
              while (fv > 0 && tf < 22) { tmpf[tf++] = (char)('0' + (int)(fv % 10)); fv /= 10; }
              while (tf < pnum) { tmpf[tf++] = '0'; }
              while (tf > 0) out[oi++] = tmpf[--tf];
            }
          }
          out[oi] = 0;
          buf_write(&b, out, (size_t)oi);
          ai++;
          continue;
        } else if (spec == 'e' || spec == 'E' || spec == 'g' || spec == 'G') {
          double dv = rs_to_double_value(rs_arg(nargs, args, ai));
          snprintf(cfmt, sizeof(cfmt), "%%%s%s.%s%c", flags, width, has_prec ? (nprec ? prec : "6") : "6", spec);
          wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, dv);
          ai++;
        } else if (spec == 'c') {
          int64_t iv = rs_to_int64(rs_arg(nargs, args, ai));
          snprintf(cfmt, sizeof(cfmt), "%%%s%sc", flags, width);
          wrote = (size_t)snprintf(tmp, sizeof(tmp), cfmt, (int)iv);
          ai++;
        } else {
          tmp[0] = '%';
          tmp[1] = spec ? spec : 0;
          tmp[2] = 0;
          wrote = 2;
        }
        buf_write(&b, tmp, wrote > sizeof(tmp) ? sizeof(tmp) : wrote);
      }
    }
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "int_of_base") == 0) {
    RsValue sv = rs_deref(rs_first_arg(nargs, args));
    int64_t base = rs_to_int64(rs_arg(nargs, args, 1));
    const char *digits = "0123456789abcdefghijklmnopqrstuvwxyz";
    int64_t sign = 1;
    int64_t acc = 0;
    size_t k = 0;
    if (base < 2 || base > 36) rs_throw("int_of_base expects a base between 2 and 36");
    if (sv.tag != RS_STR && sv.tag != RS_SYM) rs_throw("int_of_base expects a string");
    if (sv.slen > 0 && (sv.s[0] == '-' || sv.s[0] == '+')) {
      sign = sv.s[0] == '-' ? -1 : 1;
      k = 1;
    }
    if (k >= sv.slen) rs_throw("int_of_base: empty number");
    for (; k < sv.slen; k++) {
      const char *hit = strchr(digits, (char)tolower((unsigned char)sv.s[k]));
      int64_t d;
      if (!hit) rs_throw("int_of_base: invalid digit");
      d = (int64_t)(hit - digits);
      if (d >= base) rs_throw("int_of_base: invalid digit for base");
      acc = acc * base + d;
    }
    return rs_int(sign * acc);
  }
  if (strcmp(name, "to_s_base") == 0) {
    int64_t n = rs_to_int64(rs_first_arg(nargs, args));
    int64_t base = rs_to_int64(rs_arg(nargs, args, 1));
    const char *digits = "0123456789abcdefghijklmnopqrstuvwxyz";
    char buf[80];
    int bi = 0;
    int negative = n < 0;
    uint64_t v = negative ? (uint64_t)(-n) : (uint64_t)n;
    if (base < 2 || base > 36) rs_throw("to_s_base expects a base between 2 and 36");
    if (v == 0) {
      buf[bi++] = '0';
    } else {
      while (v > 0 && bi < 78) {
        buf[bi++] = digits[v % (uint64_t)base];
        v /= (uint64_t)base;
      }
    }
    if (negative) buf[bi++] = '-';
    {
      char *out = rs_xmalloc((size_t)bi + 1);
      int k;
      for (k = 0; k < bi; k++) out[k] = buf[bi - 1 - k];
      out[bi] = 0;
      return rs_strn(out, (size_t)bi);
    }
  }
  if (strcmp(name, "+") == 0) { rs_require_args(name, nargs, 2); return rs_add(args[0], args[1]); }
  if (strcmp(name, "-") == 0) {
    if (nargs == 1) {
      RsValue v = rs_deref(args[0]);
      if (v.tag == RS_INT) return rs_int((int64_t)(0ULL - (uint64_t)v.i));
      if (v.tag == RS_FLOAT) return rs_float(-v.f);
      rs_throw("undefined unary -");
    }
    rs_require_args(name, nargs, 2);
    return rs_arith("-", args[0], args[1]);
  }
  if (strcmp(name, "*") == 0) {
    RsValue a = rs_deref(rs_arg(nargs, args, 0));
    RsValue b = rs_deref(rs_arg(nargs, args, 1));
    if (a.tag == RS_STR && b.tag == RS_INT) {
      RsBuf bb;
      int64_t k;
      buf_init(&bb);
      for (k = 0; k < b.i; k++) buf_write(&bb, a.s, a.slen);
      return rs_strn(bb.data ? bb.data : "", bb.len);
    }
    if (b.tag == RS_STR && a.tag == RS_INT) {
      RsBuf bb;
      int64_t k;
      buf_init(&bb);
      for (k = 0; k < a.i; k++) buf_write(&bb, b.s, b.slen);
      return rs_strn(bb.data ? bb.data : "", bb.len);
    }
    return rs_arith("*", a, b);
  }
  if (strcmp(name, "/") == 0) { rs_require_args(name, nargs, 2); return rs_arith("/", args[0], args[1]); }
  if (strcmp(name, "%") == 0) { rs_require_args(name, nargs, 2); return rs_arith("%", args[0], args[1]); }
  if (strcmp(name, "**") == 0) { rs_require_args(name, nargs, 2); return rs_pow(args[0], args[1]); }
  if (strcmp(name, "++") == 0) { rs_require_args(name, nargs, 2); return rs_concat(args[0], args[1]); }
  if (strcmp(name, "==") == 0) { rs_require_args(name, nargs, 2); return rs_bool(rs_equal(args[0], args[1])); }
  if (strcmp(name, "!=") == 0) { rs_require_args(name, nargs, 2); return rs_bool(!rs_equal(args[0], args[1])); }
  if (strcmp(name, "<") == 0) { rs_require_args(name, nargs, 2); return rs_bool(rs_compare(args[0], args[1]) < 0); }
  if (strcmp(name, ">") == 0) { rs_require_args(name, nargs, 2); return rs_bool(rs_compare(args[0], args[1]) > 0); }
  if (strcmp(name, "<=") == 0) { rs_require_args(name, nargs, 2); return rs_bool(rs_compare(args[0], args[1]) <= 0); }
  if (strcmp(name, ">=") == 0) { rs_require_args(name, nargs, 2); return rs_bool(rs_compare(args[0], args[1]) >= 0); }
  {
    RsBuf b;
    buf_init(&b);


  if (strcmp(name, "read_bytes") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    FILE *f = fopen(path.s, "rb");
    RsList *out;
    int ch;
    if (!f) rs_throw("cannot read file");
    out = rs_list_new();
    while ((ch = fgetc(f)) != EOF) rs_list_push(out, rs_int(ch));
    fclose(f);
    return rs_list_val(out);
  }
  if (strcmp(name, "write_bytes") == 0) {
    RsValue path = rs_deref(rs_arg(nargs, args, 0));
    RsValue xs = rs_deref(rs_arg(nargs, args, 1));
    FILE *f;
    size_t k, wrote = 0;
    if (xs.tag != RS_LIST) rs_throw("write_bytes expects a list of byte values");
    f = fopen(path.s, "wb");
    if (!f) rs_throw("cannot write file");
    for (k = 0; k < xs.list->len; k++) {
      RsValue v = rs_deref(xs.list->items[k]);
      if (v.tag == RS_INT) {
        fputc((int)(v.i & 255), f);
        wrote++;
      }
    }
    fclose(f);
    return rs_int((int64_t)wrote);
  }
  if (strcmp(name, "file_size") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    FILE *f = fopen(path.s, "rb");
    long size;
    if (!f) rs_throw("cannot open file");
    fseek(f, 0, SEEK_END);
    size = ftell(f);
    fclose(f);
    return rs_int((int64_t)size);
  }
  if (strcmp(name, "file_delete") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    if (remove(path.s) != 0) rs_throw("cannot delete file");
    return rs_nil();
  }
  if (strcmp(name, "dir_list") == 0) {
    RsValue path = rs_deref(rs_first_arg(nargs, args));
    DIR *dir = opendir(path.s);
    struct dirent *ent;
    RsList *out = rs_list_new();
    if (!dir) rs_throw("cannot open directory");
    while ((ent = readdir(dir)) != NULL) {
      if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0) continue;
      rs_list_push(out, rs_str(ent->d_name));
    }
    closedir(dir);
    {
      size_t i, j;
      for (i = 0; i + 1 < out->len; i++) {
        for (j = 0; j + 1 < out->len - i; j++) {
          if (rs_compare(out->items[j + 1], out->items[j]) < 0) {
            RsValue tv = out->items[j];
            out->items[j] = out->items[j + 1];
            out->items[j + 1] = tv;
          }
        }
      }
    }
    return rs_list_val(out);
  }
  if (strcmp(name, "io_read_byte") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    int ch = fgetc(fh);
    if (ch == EOF) return rs_nil();
    return rs_int(ch);
  }
  if (strcmp(name, "io_write_byte") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    int64_t v = rs_to_int64(rs_arg(nargs, args, 1));
    fputc((int)(v & 255), fh);
    return rs_int(1);
  }
  if (strcmp(name, "ord") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag != RS_STR && v.tag != RS_SYM) rs_throw("ord expects a string");
    if (v.slen == 0) rs_throw("ord expects a non-empty string");
    return rs_int((int64_t)(unsigned char)v.s[0]);
  }
  if (strcmp(name, "chr") == 0) {
    int64_t n = rs_to_int64(rs_first_arg(nargs, args));
    char ch = (char)(n & 255);
    return rs_strn(&ch, 1);
  }
  if (strcmp(name, "region_new") == 0) {
    if (rs_region_count >= 1024) rs_throw("too many regions");
    rs_regions[rs_region_count] = rs_xmalloc(sizeof(RsRegion));
    memset(rs_regions[rs_region_count], 0, sizeof(RsRegion));
    rs_region_count++;
    return rs_int(rs_region_count);
  }
  if (strcmp(name, "region_alloc") == 0) {
    RsRegion *reg = rs_regions[rs_region_handle(rs_first_arg(nargs, args))];
    int64_t size = rs_to_int64(rs_arg(nargs, args, 1));
    void *ptr;
    if (size < 0) rs_throw("region_alloc expects a non-negative size");
    ptr = rs_xmalloc((size_t)size);
    if (reg->n >= reg->cap) {
      reg->cap = reg->cap ? reg->cap * 2 : 16;
      reg->ptrs = rs_xrealloc(reg->ptrs, sizeof(void *) * reg->cap);
    }
    reg->ptrs[reg->n++] = ptr;
    reg->bytes += (size_t)size;
    rs_alloc_event("region", (size_t)size);
    return rs_int((int64_t)(uintptr_t)ptr);
  }
  if (strcmp(name, "region_free") == 0) {
    RsRegion *reg = rs_regions[rs_region_handle(rs_first_arg(nargs, args))];
    size_t k;
    for (k = 0; k < reg->n; k++) rs_free(reg->ptrs[k]);
    reg->n = 0;
    reg->bytes = 0;
    return rs_nil();
  }
  if (strcmp(name, "region_bytes") == 0) {
    RsRegion *reg = rs_regions[rs_region_handle(rs_first_arg(nargs, args))];
    return rs_int((int64_t)reg->bytes);
  }
  if (strcmp(name, "strbuf_new") == 0) {
    RsStrBuf *sb;
    if (rs_strbuf_count >= 1024) rs_throw("too many strbufs");
    sb = rs_xmalloc(sizeof(RsStrBuf));
    sb->cap = 64;
    sb->len = 0;
    sb->data = rs_xmalloc(64);
    sb->data[0] = '\0';
    rs_strbufs[rs_strbuf_count] = sb;
    rs_strbuf_count++;
    return rs_int(rs_strbuf_count);
  }
  if (strcmp(name, "strbuf_push") == 0) {
    RsStrBuf *sb = rs_strbufs[rs_strbuf_handle(rs_first_arg(nargs, args))];
    RsValue v = rs_deref(rs_arg(nargs, args, 1));
    if (v.tag != RS_STR && v.tag != RS_SYM) rs_throw("strbuf_push expects a string");
    while (sb->len + v.slen + 1 > sb->cap) {
      size_t old = sb->cap;
      sb->cap *= 2;
      sb->data = rs_xrealloc(sb->data, sb->cap);
      rs_alloc_event("strbuf", sb->cap - old);
    }
    memcpy(sb->data + sb->len, v.s, v.slen);
    sb->len += v.slen;
    sb->data[sb->len] = '\0';
    return rs_int((int64_t)sb->len);
  }
  if (strcmp(name, "strbuf_str") == 0) {
    RsStrBuf *sb = rs_strbufs[rs_strbuf_handle(rs_first_arg(nargs, args))];
    return rs_strn(sb->data, sb->len);
  }
  if (strcmp(name, "strbuf_len") == 0) {
    RsStrBuf *sb = rs_strbufs[rs_strbuf_handle(rs_first_arg(nargs, args))];
    return rs_int((int64_t)sb->len);
  }
  if (strcmp(name, "arr_new") == 0) {
    RsArr *arr;
    if (rs_array_count >= 1024) rs_throw("too many arrays");
    arr = rs_xmalloc(sizeof(RsArr));
    memset(arr, 0, sizeof(*arr));
    rs_arrays[rs_array_count] = arr;
    rs_array_count++;
    return rs_int(rs_array_count);
  }
  if (strcmp(name, "arr_push") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    RsValue v = rs_arg(nargs, args, 1);
    if (arr->len >= arr->cap) {
      size_t old = arr->cap;
      arr->cap = arr->cap ? arr->cap * 2 : 8;
      arr->items = rs_xrealloc(arr->items, sizeof(RsValue) * arr->cap);
      rs_alloc_event("array", (arr->cap - old) * sizeof(RsValue));
    }
    arr->items[arr->len++] = v;
    return rs_int((int64_t)arr->len);
  }
  if (strcmp(name, "arr_get") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    int64_t i = rs_to_int64(rs_arg(nargs, args, 1));
    if (i < 0 || (size_t)i >= arr->len) rs_throw("array index out of bounds");
    return arr->items[i];
  }
  if (strcmp(name, "arr_set") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    int64_t i = rs_to_int64(rs_arg(nargs, args, 1));
    RsValue v = rs_arg(nargs, args, 2);
    if (i < 0 || (size_t)i >= arr->len) rs_throw("array index out of bounds");
    arr->items[i] = v;
    return v;
  }
  if (strcmp(name, "arr_len") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    return rs_int((int64_t)arr->len);
  }
  if (strcmp(name, "arr_pop") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    if (arr->len == 0) return rs_nil();
    arr->len--;
    return arr->items[arr->len];
  }
  if (strcmp(name, "arr_to_list") == 0) {
    RsArr *arr = rs_arrays[rs_array_handle(rs_first_arg(nargs, args))];
    RsList *out = rs_list_new();
    size_t k;
    for (k = 0; k < arr->len; k++) rs_list_push(out, arr->items[k]);
    return rs_list_val(out);
  }
  if (strcmp(name, "arr_from_list") == 0) {
    RsValue xs = rs_deref(rs_first_arg(nargs, args));
    RsArr *arr;
    if (xs.tag != RS_LIST) rs_throw("arr_from_list expects a list");
    if (rs_array_count >= 1024) rs_throw("too many arrays");
    arr = rs_xmalloc(sizeof(RsArr));
    memset(arr, 0, sizeof(*arr));
    {
      size_t k;
      for (k = 0; k < xs.list->len; k++) {
        if (arr->len >= arr->cap) {
          size_t old = arr->cap;
          arr->cap = arr->cap ? arr->cap * 2 : 8;
          arr->items = rs_xrealloc(arr->items, sizeof(RsValue) * arr->cap);
          rs_alloc_event("array", (arr->cap - old) * sizeof(RsValue));
        }
        arr->items[arr->len++] = xs.list->items[k];
      }
    }
    rs_arrays[rs_array_count] = arr;
    rs_array_count++;
    return rs_int(rs_array_count);
  }
  if (strcmp(name, "io_open") == 0) {
    char *path = rs_ffi_cstr(rs_first_arg(nargs, args));
    char *mode = rs_ffi_cstr(rs_arg(nargs, args, 1));
    FILE *fh = fopen(path, mode);
    rs_free(path);
    rs_free(mode);
    if (!fh) rs_throw("io_open failed");
    if (rs_io_count >= 256) { fclose(fh); rs_throw("too many io handles"); }
    rs_io_handles[rs_io_count] = fh;
    rs_io_count++;
    return rs_int(rs_io_count);
  }
  if (strcmp(name, "io_read") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    int64_t n = rs_to_int64(rs_arg(nargs, args, 1));
    char *buf;
    size_t got;
    if (n < 0) rs_throw("io_read expects a non-negative count");
    if (n == 0) return rs_str("");
    buf = rs_xmalloc((size_t)n + 1);
    got = fread(buf, 1, (size_t)n, fh);
    buf[got] = '\0';
    {
      RsValue out = rs_strn(buf, got);
      rs_free(buf);
      return out;
    }
  }
  if (strcmp(name, "io_write") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    RsValue v = rs_deref(rs_arg(nargs, args, 1));
    if (v.tag != RS_STR && v.tag != RS_SYM) rs_throw("io_write expects a string");
    return rs_int((int64_t)fwrite(v.s, 1, v.slen, fh));
  }
  if (strcmp(name, "io_close") == 0) {
    int h = rs_io_handle(rs_first_arg(nargs, args));
    fclose(rs_io_handles[h]);
    rs_io_handles[h] = NULL;
    return rs_nil();
  }
  if (strcmp(name, "io_eof") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    return rs_bool(feof(fh) != 0);
  }
  if (strcmp(name, "io_seek") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    int64_t off = rs_to_int64(rs_arg(nargs, args, 1));
    return rs_bool(fseek(fh, (long)off, SEEK_SET) == 0);
  }
  if (strcmp(name, "io_flush") == 0) {
    FILE *fh = rs_io_handles[rs_io_handle(rs_first_arg(nargs, args))];
    fflush(fh);
    return rs_nil();
  }
  if (strcmp(name, "ffi_lib") == 0) {
    char *path = rs_ffi_cstr(rs_first_arg(nargs, args));
    void *lib;
#ifdef _WIN32
    lib = (void *)LoadLibraryA(path);
#else
    lib = dlopen(path, RTLD_NOW | RTLD_LOCAL);
#endif
    rs_free(path);
    if (!lib) rs_throw("ffi_lib: cannot open library");
    if (rs_ffi_lib_count >= 128) rs_throw("too many ffi libraries");
    rs_ffi_libs[rs_ffi_lib_count] = lib;
    rs_ffi_lib_count++;
    return rs_int(rs_ffi_lib_count);
  }
  if (strcmp(name, "ffi_sym") == 0) {
    int64_t lib = rs_to_int64(rs_first_arg(nargs, args));
    char *nm = rs_ffi_cstr(rs_arg(nargs, args, 1));
    void *sym;
    if (lib < 1 || lib > rs_ffi_lib_count || !rs_ffi_libs[lib - 1]) { rs_free(nm); rs_throw("invalid ffi library handle"); }
#ifdef _WIN32
    sym = (void *)GetProcAddress((HMODULE)rs_ffi_libs[lib - 1], nm);
#else
    sym = dlsym(rs_ffi_libs[lib - 1], nm);
#endif
    rs_free(nm);
    if (!sym) rs_throw("ffi_sym: symbol not found");
    if (rs_ffi_sym_count >= 1024) rs_throw("too many ffi symbols");
    rs_ffi_syms[rs_ffi_sym_count] = sym;
    rs_ffi_sym_count++;
    return rs_int(rs_ffi_sym_count);
  }
  if (strcmp(name, "ffi_close") == 0) {
    int64_t lib = rs_to_int64(rs_first_arg(nargs, args));
    if (lib < 1 || lib > rs_ffi_lib_count || !rs_ffi_libs[lib - 1]) rs_throw("invalid ffi library handle");
#ifndef _WIN32
    dlclose(rs_ffi_libs[lib - 1]);
#endif
    rs_ffi_libs[lib - 1] = NULL;
    return rs_nil();
  }
  if (strcmp(name, "ffi_call") == 0) {
    void *fp = rs_ffi_sym_ptr(rs_first_arg(nargs, args));
    char *sig = rs_ffi_cstr(rs_arg(nargs, args, 1));
    RsValue xs = rs_deref(rs_arg(nargs, args, 2));
    int64_t iv[RS_FFI_MAX];
    double dv[RS_FFI_MAX];
    int kinds[RS_FFI_MAX];
    char *freed[RS_FFI_MAX];
    int n = 0, key = 0, si = 0, k;
    int64_t ri = 0;
    double rd = 0.0;
    char ret;
    RsValue out;
    if (xs.tag != RS_LIST) { rs_free(sig); rs_throw("ffi_call expects a list of arguments"); }
    memset(iv, 0, sizeof(iv));
    memset(dv, 0, sizeof(dv));
    memset(kinds, 0, sizeof(kinds));
    memset(freed, 0, sizeof(freed));
    while (sig[si] && sig[si] != ')') {
      char c = sig[si];
      if (n >= RS_FFI_MAX) { rs_free(sig); rs_throw("ffi_call supports at most 4 arguments"); }
      if (c == 'd') {
        dv[n] = rs_to_double_value(rs_deref(xs.list->items[n]));
        kinds[n] = 2;
        key |= (1 << n);
      } else if (c == 's') {
        freed[n] = rs_ffi_cstr(xs.list->items[n]);
        iv[n] = (int64_t)(uintptr_t)freed[n];
        kinds[n] = 1;
      } else {
        iv[n] = rs_to_int64(rs_deref(xs.list->items[n]));
        kinds[n] = 1;
      }
      n++;
      si++;
    }
    ret = (sig[si] == ')') ? sig[si + 1] : sig[si];
    if (!ret) ret = 'i';
    if (ret == 'd') {
      switch (n) {
        case 0: rd = rs_ffi_g0_rd(fp, iv, dv); break;
        case 1: rd = (key & 1) ? rs_ffi_d1_rd(fp, iv, dv) : rs_ffi_g1_rd(fp, iv, dv); break;
        case 2:
          if (key == 0) rd = rs_ffi_g2_rd(fp, iv, dv);
          else if (key == 1) rd = rs_ffi_gd2_rd(fp, iv, dv);
          else if (key == 2) rd = rs_ffi_dg2_rd(fp, iv, dv);
          else rd = rs_ffi_d2_rd(fp, iv, dv);
          break;
        case 3:
          if (key == 0) rd = rs_ffi_g3_rd(fp, iv, dv);
          else if (key == 1) rd = rs_ffi_dgg3_rd(fp, iv, dv);
          else if (key == 2) rd = rs_ffi_gdg3_rd(fp, iv, dv);
          else if (key == 3) rd = rs_ffi_ddg3_rd(fp, iv, dv);
          else if (key == 4) rd = rs_ffi_ggd3_rd(fp, iv, dv);
          else if (key == 5) rd = rs_ffi_dgd3_rd(fp, iv, dv);
          else if (key == 6) rd = rs_ffi_gdd3_rd(fp, iv, dv);
          else rd = rs_ffi_d3_rd(fp, iv, dv);
          break;
        default:
          if (key == 0) rd = rs_ffi_g4_rd(fp, iv, dv);
          else if (key == 1) rd = rs_ffi_dggg4_rd(fp, iv, dv);
          else if (key == 2) rd = rs_ffi_gdgg4_rd(fp, iv, dv);
          else if (key == 3) rd = rs_ffi_ddgg4_rd(fp, iv, dv);
          else if (key == 4) rd = rs_ffi_ggdg4_rd(fp, iv, dv);
          else if (key == 5) rd = rs_ffi_dgdg4_rd(fp, iv, dv);
          else if (key == 6) rd = rs_ffi_gddg4_rd(fp, iv, dv);
          else if (key == 7) rd = rs_ffi_dddg4_rd(fp, iv, dv);
          else if (key == 8) rd = rs_ffi_gggd4_rd(fp, iv, dv);
          else if (key == 9) rd = rs_ffi_dggd4_rd(fp, iv, dv);
          else if (key == 10) rd = rs_ffi_gdgd4_rd(fp, iv, dv);
          else if (key == 11) rd = rs_ffi_ddgd4_rd(fp, iv, dv);
          else if (key == 12) rd = rs_ffi_ggdd4_rd(fp, iv, dv);
          else if (key == 13) rd = rs_ffi_dgdd4_rd(fp, iv, dv);
          else if (key == 14) rd = rs_ffi_gddd4_rd(fp, iv, dv);
          else rd = rs_ffi_d4_rd(fp, iv, dv);
          break;
      }
      out = rs_float(rd);
    } else {
      switch (n) {
        case 0: ri = rs_ffi_g0_ri(fp, iv, dv); break;
        case 1: ri = (key & 1) ? rs_ffi_d1_ri(fp, iv, dv) : rs_ffi_g1_ri(fp, iv, dv); break;
        case 2:
          if (key == 0) ri = rs_ffi_g2_ri(fp, iv, dv);
          else if (key == 1) ri = rs_ffi_gd2_ri(fp, iv, dv);
          else if (key == 2) ri = rs_ffi_dg2_ri(fp, iv, dv);
          else ri = rs_ffi_d2_ri(fp, iv, dv);
          break;
        case 3:
          if (key == 0) ri = rs_ffi_g3_ri(fp, iv, dv);
          else if (key == 1) ri = rs_ffi_dgg3_ri(fp, iv, dv);
          else if (key == 2) ri = rs_ffi_gdg3_ri(fp, iv, dv);
          else if (key == 3) ri = rs_ffi_ddg3_ri(fp, iv, dv);
          else if (key == 4) ri = rs_ffi_ggd3_ri(fp, iv, dv);
          else if (key == 5) ri = rs_ffi_dgd3_ri(fp, iv, dv);
          else if (key == 6) ri = rs_ffi_gdd3_ri(fp, iv, dv);
          else ri = rs_ffi_d3_ri(fp, iv, dv);
          break;
        default:
          if (key == 0) ri = rs_ffi_g4_ri(fp, iv, dv);
          else if (key == 1) ri = rs_ffi_dggg4_ri(fp, iv, dv);
          else if (key == 2) ri = rs_ffi_gdgg4_ri(fp, iv, dv);
          else if (key == 3) ri = rs_ffi_ddgg4_ri(fp, iv, dv);
          else if (key == 4) ri = rs_ffi_ggdg4_ri(fp, iv, dv);
          else if (key == 5) ri = rs_ffi_dgdg4_ri(fp, iv, dv);
          else if (key == 6) ri = rs_ffi_gddg4_ri(fp, iv, dv);
          else if (key == 7) ri = rs_ffi_dddg4_ri(fp, iv, dv);
          else if (key == 8) ri = rs_ffi_gggd4_ri(fp, iv, dv);
          else if (key == 9) ri = rs_ffi_dggd4_ri(fp, iv, dv);
          else if (key == 10) ri = rs_ffi_gdgd4_ri(fp, iv, dv);
          else if (key == 11) ri = rs_ffi_ddgd4_ri(fp, iv, dv);
          else if (key == 12) ri = rs_ffi_ggdd4_ri(fp, iv, dv);
          else if (key == 13) ri = rs_ffi_dgdd4_ri(fp, iv, dv);
          else if (key == 14) ri = rs_ffi_gddd4_ri(fp, iv, dv);
          else ri = rs_ffi_d4_ri(fp, iv, dv);
          break;
      }
      if (ret == 's') out = rs_str((const char *)(uintptr_t)ri);
      else if (ret == 'v') out = rs_nil();
      else out = rs_int(ri);
    }
    for (k = 0; k < RS_FFI_MAX; k++) {
      if (freed[k]) rs_free(freed[k]);
    }
    rs_free(sig);
    return out;
  }
  if (strcmp(name, "mem_stats") == 0) {
    RsDict *d = rs_dict_new();
    rs_dict_set(d, rs_str("allocs"), rs_int((int64_t)rs_alloc_count));
    rs_dict_set(d, rs_str("bytes"), rs_int((int64_t)rs_alloc_bytes));
    rs_dict_set(d, rs_str("regions"), rs_int(rs_region_count));
    rs_dict_set(d, rs_str("strbufs"), rs_int(rs_strbuf_count));
    rs_dict_set(d, rs_str("arrays"), rs_int(rs_array_count));
    rs_dict_set(d, rs_str("io"), rs_int(rs_io_count));
    rs_dict_set(d, rs_str("ffi_libs"), rs_int(rs_ffi_lib_count));
    rs_dict_set(d, rs_str("ffi_syms"), rs_int(rs_ffi_sym_count));
    return rs_dict_val(d);
  }
  if (strcmp(name, "set_alloc_hook") == 0) {
    RsValue fn = rs_deref(rs_first_arg(nargs, args));
    if (fn.tag != RS_FUNC && fn.tag != RS_NIL) rs_throw("set_alloc_hook expects a function or nil");
    rs_alloc_hook = fn;
    return rs_nil();
  }
  if (strcmp(name, "str_reverse") == 0) {
    rs_require_args(name, nargs, 1);
    return rs_ext_str_reverse(rs_ext_need_str(name, rs_arg(nargs, args, 0)));
  }
  if (strcmp(name, "str_repeat") == 0) {
    RsValue sv;
    int64_t n;
    rs_require_args(name, nargs, 2);
    sv = rs_ext_need_str(name, rs_arg(nargs, args, 0));
    n = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    return rs_ext_str_repeat(sv, n);
  }
  if (strcmp(name, "str_pad_left") == 0 || strcmp(name, "str_pad_right") == 0) {
    RsValue sv, chv;
    int64_t width;
    int left = strcmp(name, "str_pad_left") == 0;
    if (nargs != 2 && nargs != 3) {
      RsBuf ab;
      buf_init(&ab);
      buf_printf(&ab, "%s expects 2 or 3 arguments, got %d", name, nargs);
      rs_throw_value(rs_str(ab.data ? ab.data : "arity error"));
    }
    sv = rs_ext_need_str(name, rs_arg(nargs, args, 0));
    width = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    chv = nargs == 3 ? rs_deref(args[2]) : rs_nil();
    return rs_ext_str_pad(sv, width, left, chv);
  }
  if (strcmp(name, "str_trim") == 0) {
    RsValue v = rs_ext_need_str(name, rs_first_arg(nargs, args));
    size_t n = 0;
    char *t = rs_trim_ws(v.s, v.slen, &n);
    RsValue out = rs_strn(t, n);
    rs_free(t);
    return out;
  }
  if (strcmp(name, "str_trim_start") == 0) {
    return rs_ext_str_trim_dir(rs_ext_need_str(name, rs_first_arg(nargs, args)), -1);
  }
  if (strcmp(name, "str_trim_end") == 0) {
    return rs_ext_str_trim_dir(rs_ext_need_str(name, rs_first_arg(nargs, args)), 1);
  }
  if (strcmp(name, "str_count") == 0) {
    RsValue sv, sub;
    rs_require_args(name, nargs, 2);
    sv = rs_ext_need_str(name, rs_arg(nargs, args, 0));
    sub = rs_ext_need_str(name, rs_arg(nargs, args, 1));
    return rs_int(rs_ext_count_sub(sv.s, sv.slen, sub.s, sub.slen));
  }
  if (strcmp(name, "str_starts_any") == 0 || strcmp(name, "str_ends_any") == 0) {
    RsValue sv, pv;
    int want_start = strcmp(name, "str_starts_any") == 0;
    rs_require_args(name, nargs, 2);
    sv = rs_ext_need_str(name, rs_arg(nargs, args, 0));
    pv = rs_deref(rs_arg(nargs, args, 1));
    return rs_bool(rs_ext_str_any_edge(sv, pv, want_start));
  }
  if (strcmp(name, "str_slice_chars") == 0) {
    RsValue sv;
    int64_t start, end, len;
    rs_require_args(name, nargs, 3);
    sv = rs_ext_need_str(name, rs_arg(nargs, args, 0));
    start = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    end = rs_ext_need_int(name, rs_arg(nargs, args, 2));
    len = (int64_t)sv.slen;
    if (start < 0) start = 0;
    if (start > len) start = len;
    if (end < 0) end = 0;
    if (end > len) end = len;
    if (end < start) end = start;
    return rs_strn(sv.s + start, (size_t)(end - start));
  }
  if (strcmp(name, "str_is_blank") == 0) {
    RsValue v = rs_ext_need_str(name, rs_first_arg(nargs, args));
    size_t j;
    int blank = 1;
    for (j = 0; j < v.slen; j++) {
      if (!isspace((unsigned char)v.s[j])) { blank = 0; break; }
    }
    return rs_bool(blank);
  }
  if (strcmp(name, "str_title") == 0) {
    return rs_ext_str_title(rs_ext_need_str(name, rs_first_arg(nargs, args)));
  }
  if (strcmp(name, "str_camel") == 0) {
    return rs_ext_str_camel(rs_ext_need_str(name, rs_first_arg(nargs, args)));
  }
  if (strcmp(name, "str_snake") == 0) {
    return rs_ext_str_delim_case(rs_ext_need_str(name, rs_first_arg(nargs, args)), '_');
  }
  if (strcmp(name, "str_kebab") == 0) {
    return rs_ext_str_delim_case(rs_ext_need_str(name, rs_first_arg(nargs, args)), '-');
  }
  if (strcmp(name, "int_abs_diff") == 0) {
    int64_t a, b, d;
    rs_require_args(name, nargs, 2);
    a = rs_ext_need_int(name, rs_arg(nargs, args, 0));
    b = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    d = (int64_t)((uint64_t)a - (uint64_t)b);
    return rs_int(d < 0 ? (int64_t)(0ULL - (uint64_t)d) : d);
  }
  if (strcmp(name, "int_sign") == 0) {
    int64_t x = rs_ext_need_int(name, rs_first_arg(nargs, args));
    return rs_int(x > 0 ? 1 : (x < 0 ? -1 : 0));
  }
  if (strcmp(name, "float_floor0") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    if (v.tag == RS_INT) return v;
    if (v.tag != RS_FLOAT) rs_throw("float_floor0 expects a Number");
    return rs_int((int64_t)floor(v.f));
  }
  if (strcmp(name, "int_between") == 0) {
    int64_t x, lo, hi;
    rs_require_args(name, nargs, 3);
    x = rs_ext_need_int(name, rs_arg(nargs, args, 0));
    lo = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    hi = rs_ext_need_int(name, rs_arg(nargs, args, 2));
    return rs_bool(x >= lo && x <= hi);
  }
  if (strcmp(name, "num_round_to") == 0) {
    double x;
    int64_t n;
    rs_require_args(name, nargs, 2);
    x = rs_ext_need_num(name, rs_arg(nargs, args, 0));
    n = rs_ext_need_int(name, rs_arg(nargs, args, 1));
    if (n < 0 || n > 17) rs_throw("num_round_to expects 0..17 decimal places");
    return rs_ext_num_round_to(x, n);
  }
  if (strcmp(name, "int_log2") == 0) {
    int64_t x = rs_ext_need_int(name, rs_first_arg(nargs, args));
    int64_t k = 0;
    if (x < 1) rs_throw("int_log2 expects an integer >= 1");
    while (x > 1) { x >>= 1; k++; }
    return rs_int(k);
  }
  if (strcmp(name, "int_pow10") == 0) {
    int64_t n = rs_ext_need_int(name, rs_first_arg(nargs, args));
    if (n < 0 || n > 18) rs_throw("int_pow10 expects an exponent in 0..18");
    return rs_int(rs_ext_pow10_i64(n));
  }
  if (strcmp(name, "float_is_nan") == 0 || strcmp(name, "float_is_inf") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    int nan_check = strcmp(name, "float_is_nan") == 0;
    if (v.tag == RS_INT) return rs_bool(0);
    if (v.tag != RS_FLOAT) {
      RsBuf eb;
      buf_init(&eb);
      buf_printf(&eb, "%s expects a Number", name);
      rs_throw_value(rs_str(eb.data ? eb.data : "type error"));
    }
    return rs_bool(nan_check ? isnan(v.f) : isinf(v.f));
  }
  if (strcmp(name, "int_gcd_list") == 0 || strcmp(name, "int_lcm_list") == 0) {
    RsValue v = rs_deref(rs_first_arg(nargs, args));
    int64_t acc;
    size_t j;
    int want_lcm = strcmp(name, "int_lcm_list") == 0;
    if (v.tag != RS_LIST) {
      RsBuf eb;
      buf_init(&eb);
      buf_printf(&eb, "%s expects a List", name);
      rs_throw_value(rs_str(eb.data ? eb.data : "type error"));
    }
    acc = want_lcm ? 1 : 0;
    for (j = 0; j < v.list->len; j++) {
      int64_t x = rs_ext_need_int(name, v.list->items[j]);
      if (want_lcm) {
        if (x == 0 || acc == 0) { acc = 0; break; }
        {
          int64_t g = rs_ext_gcd_i64(acc, x);
          int64_t ax = x < 0 ? -x : x;
          acc = (int64_t)((uint64_t)(acc / g) * (uint64_t)ax);
        }
      } else {
        acc = rs_ext_gcd_i64(acc, x);
      }
    }
    return rs_int(acc);
  }
  if (strcmp(name, "list_sum_ints") == 0) {
    return rs_int(rs_ext_list_int_fold(rs_first_arg(nargs, args), name, 0));
  }
  if (strcmp(name, "list_product") == 0) {
    return rs_int(rs_ext_list_int_fold(rs_first_arg(nargs, args), name, 1));
  }
  if (strcmp(name, "list_min_idx") == 0) {
    return rs_int(rs_ext_list_edge_idx(rs_first_arg(nargs, args), name, 1));
  }
  if (strcmp(name, "list_max_idx") == 0) {
    return rs_int(rs_ext_list_edge_idx(rs_first_arg(nargs, args), name, 0));
  }
  if (strcmp(name, "list_reverse_copy") == 0) {
    RsValue v = rs_ext_need_list(name, rs_first_arg(nargs, args));
    RsList *out = rs_list_new();
    int j;
    for (j = (int)v.list->len - 1; j >= 0; j--) rs_list_push(out, v.list->items[j]);
    return rs_list_val(out);
  }
  if (strcmp(name, "list_contains_idx") == 0) {
    rs_require_args(name, nargs, 2);
    return rs_int(rs_ext_list_find(rs_arg(nargs, args, 0), rs_deref(rs_arg(nargs, args, 1))));
  }
  if (strcmp(name, "dict_keys_list") == 0) {
    RsValue v = rs_ext_need_dict(name, rs_first_arg(nargs, args));
    RsList *out = rs_list_new();
    size_t j;
    for (j = 0; j < v.dict->len; j++) rs_list_push(out, v.dict->items[j].key);
    return rs_list_val(out);
  }
  if (strcmp(name, "dict_values_list") == 0) {
    RsValue v = rs_ext_need_dict(name, rs_first_arg(nargs, args));
    RsList *out = rs_list_new();
    size_t j;
    for (j = 0; j < v.dict->len; j++) rs_list_push(out, v.dict->items[j].val);
    return rs_list_val(out);
  }
  if (strcmp(name, "dict_has") == 0) {
    RsValue dv, kv, found;
    rs_require_args(name, nargs, 2);
    dv = rs_ext_need_dict(name, rs_arg(nargs, args, 0));
    kv = rs_deref(rs_arg(nargs, args, 1));
    return rs_bool(rs_dict_get(dv.dict, kv, &found));
  }
  if (strcmp(name, "dict_merge3") == 0) {
    rs_require_args(name, nargs, 3);
    return rs_ext_dict_merge3(rs_arg(nargs, args, 0), rs_arg(nargs, args, 1), rs_arg(nargs, args, 2));
  }
  if (strcmp(name, "list_chunk") == 0) {
    RsValue cv;
    rs_require_args(name, nargs, 2);
    cv = rs_arg(nargs, args, 1);
    return rs_ext_list_chunk(rs_arg(nargs, args, 0), rs_ext_need_int(name, cv));
  }
  if (strcmp(name, "list_windows") == 0) {
    RsValue cv;
    rs_require_args(name, nargs, 2);
    cv = rs_arg(nargs, args, 1);
    return rs_ext_list_windows(rs_arg(nargs, args, 0), rs_ext_need_int(name, cv));
  }
  if (strcmp(name, "list_zip3") == 0) {
    rs_require_args(name, nargs, 3);
    return rs_ext_list_zip3(rs_arg(nargs, args, 0), rs_arg(nargs, args, 1), rs_arg(nargs, args, 2));
  }
  if (strcmp(name, "list_flatten1") == 0) {
    return rs_ext_list_flatten1(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "list_sort_ints_desc") == 0) {
    return rs_ext_list_sort_ints_desc(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "list_uniq_by") == 0) {
    rs_require_args(name, nargs, 2);
    return rs_ext_list_uniq_by(rs_arg(nargs, args, 0), rs_arg(nargs, args, 1));
  }
  if (strcmp(name, "str_from_bytes") == 0) {
    return rs_ext_str_from_bytes(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "bytes_from_str") == 0) {
    return rs_bytes_from_str(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "int_to_digits") == 0) {
    return rs_int_to_digits(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "digits_to_int") == 0) {
    return rs_digits_to_int(rs_first_arg(nargs, args));
  }
  if (strcmp(name, "str_pad_num") == 0) {
    rs_require_args(name, nargs, 2);
    return rs_str_pad_num(rs_arg(nargs, args, 0), rs_arg(nargs, args, 1));
  }
    buf_puts(&b, "unknown builtin ");
    buf_puts(&b, name);
    rs_throw_value(rs_str(b.data ? b.data : "unknown builtin"));
  }
  return rs_nil();
}



static int rs_is_class_dict(RsValue v) {
  RsValue found;
  if (v.tag != RS_DICT) return 0;
  return rs_dict_get(v.dict, rs_sym("__class"), &found) && found.tag == RS_BOOL && found.b;
}

static int rs_class_lookup(RsDict *klass, const char *name, RsValue *out) {
  RsValue found;
  RsValue parent;
  if (rs_dict_get(klass, rs_sym(name), &found)) { *out = found; return 1; }
  if (rs_dict_get(klass, rs_str(name), &found)) { *out = found; return 1; }
  if (rs_dict_get(klass, rs_sym("__parent"), &parent)) {
    parent = rs_deref(parent);
    if (parent.tag == RS_DICT) return rs_class_lookup(parent.dict, name, out);
    if (parent.tag == RS_OBJECT) return rs_class_lookup(parent.obj->klass.dict, name, out);
  }
  return 0;
}

static RsValue rs_call_with_recv(RsValue fn, RsValue recv, int nargs, RsValue *args) {
  RsValue *all = rs_xmalloc(sizeof(RsValue) * (size_t)(nargs + 1));
  int i;
  all[0] = recv;
  for (i = 0; i < nargs; i++) all[i + 1] = args[i];
  return rs_call(fn, nargs + 1, all);
}

static int rs_value_str_eq(RsValue v, const char *s) {
  size_t len;
  v = rs_deref(v);
  if (v.tag != RS_STR && v.tag != RS_SYM) return 0;
  len = strlen(s);
  return v.slen == len && memcmp(v.s, s, len) == 0;
}

static int rs_find_super_parent(RsDict *klass, const char *dname, size_t dlen, RsValue *out) {
  RsValue nm;
  RsValue parent;
  if (rs_dict_get(klass, rs_sym("__name"), &nm) || rs_dict_get(klass, rs_str("__name"), &nm)) {
    RsValue nv = rs_deref(nm);
    if ((nv.tag == RS_STR || nv.tag == RS_SYM) && nv.slen == dlen && memcmp(nv.s, dname, dlen) == 0) {
      if (rs_dict_get(klass, rs_sym("__parent"), &parent) || rs_dict_get(klass, rs_str("__parent"), &parent)) {
        *out = rs_deref(parent);
        return 1;
      }
      return 0;
    }
  }
  if (rs_dict_get(klass, rs_sym("__parent"), &parent) || rs_dict_get(klass, rs_str("__parent"), &parent)) {
    RsValue pv = rs_deref(parent);
    if (pv.tag == RS_DICT) return rs_find_super_parent(pv.dict, dname, dlen, out);
    if (pv.tag == RS_OBJECT) return rs_find_super_parent(pv.obj->klass.dict, dname, dlen, out);
  }
  return 0;
}

static int rs_super_parts(const char *name, const char **dname, size_t *dlen, const char **real) {
  const char *rest = name + 8;
  const char *dot = strchr(rest, '.');
  if (!dot) { *dname = rest; *dlen = 0; *real = rest; return 0; }
  *dname = rest;
  *dlen = (size_t)(dot - rest);
  *real = dot + 1;
  return 1;
}

static RsValue rs_method(RsValue recv, const char *name, int nargs, RsValue *args) {
  size_t name_len = strlen(name);
  recv = rs_deref(recv);
  if (recv.tag == RS_OBJECT) {
    if (name_len >= 8 && strncmp(name, "__field_", 8) == 0) {
      RsValue field;
      const char *fld = name + 8;
      if (rs_dict_get(recv.obj->fields, rs_sym(fld), &field)) return field;
      if (rs_dict_get(recv.obj->fields, rs_str(fld), &field)) return field;
      return rs_nil();
    }
    if (name_len >= 11 && strncmp(name, "__setfield_", 11) == 0) {
      RsValue key;
      if (nargs != 1) rs_throw("field assignment expects one value");
      key = rs_strn(name + 11, name_len - 11);
      rs_dict_set(recv.obj->fields, key, args[0]);
      return args[0];
    }
    if (name_len >= 8 && strncmp(name, "__super_", 8) == 0) {
      RsValue parent;
      RsValue method_fn;
      const char *dname;
      const char *real;
      size_t dlen;
      int has_def = rs_super_parts(name, &dname, &dlen, &real);
      if (has_def) {
        if (!rs_find_super_parent(recv.obj->klass.dict, dname, dlen, &parent))
          rs_throw("no superclass method");
      } else {
        if (!rs_dict_get(recv.obj->klass.dict, rs_sym("__parent"), &parent) &&
            !rs_dict_get(recv.obj->klass.dict, rs_str("__parent"), &parent))
          rs_throw("no superclass method");
        parent = rs_deref(parent);
      }
      if (parent.tag == RS_DICT && rs_class_lookup(parent.dict, real, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
      if (parent.tag == RS_OBJECT && rs_class_lookup(parent.obj->klass.dict, real, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
      rs_throw("no superclass method");
    }
    if (name_len > 1 && name[name_len - 1] == '=' && nargs == 1) {
      RsValue method_fn;
      if (rs_class_lookup(recv.obj->klass.dict, name, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
      {
        RsValue key = rs_strn(name, name_len - 1);
        rs_dict_set(recv.obj->fields, key, args[0]);
        return args[0];
      }
    }
    {
      RsValue method_fn;
      if (rs_class_lookup(recv.obj->klass.dict, name, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
    }
    {
      RsValue field;
      if (rs_dict_get(recv.obj->fields, rs_sym(name), &field) ||
          rs_dict_get(recv.obj->fields, rs_str(name), &field)) {
        RsValue fv = rs_deref(field);
        if (nargs > 0 && fv.tag == RS_FUNC) return rs_call(fv, nargs, args);
        return field;
      }
    }
    rs_throw("undefined method");
  }
  if (recv.tag == RS_DICT && rs_is_class_dict(recv)) {
    if (strcmp(name, "new") == 0) {
      RsObject *obj = rs_xmalloc(sizeof(RsObject));
      RsValue instance;
      RsValue init_fn;
      memset(obj, 0, sizeof(*obj));
      obj->fields = rs_dict_new();
      obj->klass = recv;
      instance = rs_make(RS_OBJECT);
      instance.obj = obj;
      if (rs_class_lookup(recv.dict, "init", &init_fn))
        (void)rs_call_with_recv(init_fn, instance, nargs, args);
      return instance;
    }
    if (name_len >= 8 && strncmp(name, "__super_", 8) == 0) {
      RsValue parent;
      RsValue method_fn;
      const char *dname;
      const char *real;
      size_t dlen;
      int has_def = rs_super_parts(name, &dname, &dlen, &real);
      if (has_def) {
        if (!rs_find_super_parent(recv.dict, dname, dlen, &parent))
          rs_throw("no superclass method");
      } else {
        if (!rs_dict_get(recv.dict, rs_sym("__parent"), &parent) &&
            !rs_dict_get(recv.dict, rs_str("__parent"), &parent))
          rs_throw("no superclass method");
        parent = rs_deref(parent);
      }
      if (parent.tag == RS_DICT && rs_class_lookup(parent.dict, real, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
      if (parent.tag == RS_OBJECT && rs_class_lookup(parent.obj->klass.dict, real, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
      rs_throw("no superclass method");
    }
    if (strcmp(name, "class_name") == 0) return rs_str(rs_class_name(recv));
    {
      RsValue method_fn;
      if (rs_class_lookup(recv.dict, name, &method_fn))
        return rs_call_with_recv(method_fn, recv, nargs, args);
    }
    rs_throw("undefined class method");
  }
  if (recv.tag == RS_DICT && name_len > 1 && name[name_len - 1] == '=' && nargs == 1) {
    RsDict *copy = rs_dict_new();
    RsValue key = rs_sym(name);
    size_t ci;
    key.slen = name_len - 1;
    for (ci = 0; ci < recv.dict->len; ci++) rs_dict_set(copy, recv.dict->items[ci].key, recv.dict->items[ci].val);
    rs_dict_set(copy, key, args[0]);
    return rs_dict_val(copy);
  }
  if (strcmp(name, "to_s") == 0) {
    char *s = rs_to_cstr(recv, 0);
    RsValue out = rs_str(s);
    rs_free(s);
    return out;
  }
  if (strcmp(name, "inspect") == 0) {
    char *s = rs_to_cstr(recv, 1);
    RsValue out = rs_str(s);
    rs_free(s);
    return out;
  }
  if (strcmp(name, "to_i") == 0) return rs_int(rs_to_int64(recv));
  if (strcmp(name, "to_f") == 0) return rs_float(rs_to_double_value(recv));
  if (strcmp(name, "class") == 0 || strcmp(name, "type") == 0) return rs_str(rs_type_name(recv));
  if (strcmp(name, "nil?") == 0) return rs_bool(recv.tag == RS_NIL);
  if (strcmp(name, "empty?") == 0) {
    if (recv.tag == RS_LIST) return rs_bool(recv.list->len == 0);
    if (recv.tag == RS_STR) return rs_bool(recv.slen == 0);
    if (recv.tag == RS_DICT) return rs_bool(recv.dict->len == 0);
    return rs_bool(0);
  }
  if (strcmp(name, "zero?") == 0) {
    if (recv.tag == RS_INT) return rs_bool(recv.i == 0);
    if (recv.tag == RS_FLOAT) return rs_bool(recv.f == 0);
    return rs_bool(0);
  }
  if (strcmp(name, "times") == 0) {
    int64_t k;
    if (recv.tag != RS_INT) rs_throw("times expects an integer receiver");
    if (nargs != 1) rs_throw("times expects a block");
    for (k = 0; k < recv.i; k++) (void)rs_call1(args[0], rs_int(k));
    
    return rs_nil();
  }
  if (strcmp(name, "length") == 0 || strcmp(name, "size") == 0) return rs_int(rs_length(recv));
  if (strcmp(name, "pad_left") == 0 || strcmp(name, "pad_right") == 0) {
    int64_t n = rs_to_int64(rs_arg(nargs, args, 0));
    char *sv = rs_to_cstr(recv, 0);
    size_t slen = strlen(sv);
    int64_t padn = n > (int64_t)slen ? n - (int64_t)slen : 0;
    RsBuf b;
    int64_t k;
    buf_init(&b);
    if (strcmp(name, "pad_left") == 0) {
      for (k = 0; k < padn; k++) buf_putc(&b, ' ');
      buf_write(&b, sv, slen);
    } else {
      buf_write(&b, sv, slen);
      for (k = 0; k < padn; k++) buf_putc(&b, ' ');
    }
    rs_free(sv);
    return rs_strn(b.data ? b.data : "", b.len);
  }
  if (strcmp(name, "include?") == 0 || strcmp(name, "contains") == 0 || strcmp(name, "contains?") == 0) {
    if (nargs != 1) rs_throw("include? expects one argument");
    if (recv.tag == RS_STR) {
      RsValue needle = rs_deref(args[0]);
      return rs_bool(rs_find_substr(recv.s, recv.slen, needle.s, needle.slen) >= 0);
    }
    if (recv.tag == RS_LIST) {
      size_t j;
      for (j = 0; j < recv.list->len; j++) if (rs_equal(args[0], recv.list->items[j])) return rs_bool(1);
      return rs_bool(0);
    }
    if (recv.tag == RS_DICT) {
      RsValue found;
      return rs_bool(rs_dict_get(recv.dict, args[0], &found));
    }
    rs_throw("include? expects a string, list or dict");
  }
  if (strcmp(name, "start_with?") == 0 || strcmp(name, "starts_with?") == 0) {
    RsValue needle = rs_deref(rs_arg(nargs, args, 0));
    return rs_bool(recv.slen >= needle.slen && memcmp(recv.s, needle.s, needle.slen) == 0);
  }
  if (strcmp(name, "end_with?") == 0 || strcmp(name, "ends_with?") == 0) {
    RsValue needle = rs_deref(rs_arg(nargs, args, 0));
    return rs_bool(recv.slen >= needle.slen && memcmp(recv.s + recv.slen - needle.slen, needle.s, needle.slen) == 0);
  }
  if (strcmp(name, "chars") == 0) {
    RsList *out = rs_list_new();
    size_t j;
    if (recv.tag != RS_STR) rs_throw("chars expects a string");
    for (j = 0; j < recv.slen; j++) rs_list_push(out, rs_strn(recv.s + j, 1));
    return rs_list_val(out);
  }
  if (strcmp(name, "gsub") == 0) {
    RsValue oldv = rs_deref(rs_arg(nargs, args, 0));
    RsValue newv = rs_deref(rs_arg(nargs, args, 1));
    return rs_replace_str(recv, oldv.s, oldv.slen, newv.s, newv.slen);
  }
  if (strcmp(name, "push") == 0 || strcmp(name, "append") == 0) {
    RsList *out;
    size_t j;
    if (recv.tag != RS_LIST) rs_throw("push expects a list receiver");
    out = rs_to_list_copy(recv);
    rs_list_push(out, rs_arg(nargs, args, 0));
    (void)j;
    return rs_list_val(out);
  }
  if (recv.tag == RS_DICT) {
    if (strcmp(name, "get") == 0) {
      RsValue found;
      if (nargs < 1) rs_throw("get expects a key");
      if (rs_dict_get(recv.dict, args[0], &found)) return found;
      return nargs >= 2 ? args[1] : rs_nil();
    }
    if (strcmp(name, "keys") == 0 || strcmp(name, "key?") == 0) {
      if (strcmp(name, "key?") == 0) {
        RsValue found;
        return rs_bool(rs_dict_get(recv.dict, rs_arg(nargs, args, 0), &found));
      }
      {
        RsList *out = rs_list_new();
        size_t j;
        for (j = 0; j < recv.dict->len; j++) rs_list_push(out, recv.dict->items[j].key);
        return rs_list_val(out);
      }
    }
    if (strcmp(name, "values") == 0) {
      RsList *out = rs_list_new();
      size_t j;
      for (j = 0; j < recv.dict->len; j++) rs_list_push(out, recv.dict->items[j].val);
      return rs_list_val(out);
    }
    if (strcmp(name, "has_key?") == 0) {
      RsValue found;
      return rs_bool(rs_dict_get(recv.dict, rs_arg(nargs, args, 0), &found));
    }
    {
      RsValue found;
      if (rs_dict_get(recv.dict, rs_sym(name), &found)) return found;
      if (rs_dict_get(recv.dict, rs_str(name), &found)) return found;
    }
  }
  if (strcmp(name, "split") == 0) {
    RsValue *combined = rs_xmalloc(sizeof(RsValue) * (size_t)(nargs + 1));
    int j;
    for (j = 0; j < nargs; j++) combined[j] = args[j];
    combined[nargs] = recv;
    return rs_builtin_by_name("split", nargs + 1, combined);
  }
  {
    int id = rs_builtin_id(name);
    if (id >= 0) {
      RsValue *combined = rs_xmalloc(sizeof(RsValue) * (size_t)(nargs + 1));
      int j;
      if (rs_is_ho_partial_name(name)) {
        for (j = 0; j < nargs; j++) combined[j] = args[j];
        combined[nargs] = recv;
        return rs_builtin_dispatch(id, nargs + 1, combined);
      }
      combined[0] = recv;
      for (j = 0; j < nargs; j++) combined[j + 1] = args[j];
      return rs_builtin_dispatch(id, nargs + 1, combined);
    }
  }
  if (strcmp(name, "lstrip") == 0 || strcmp(name, "rstrip") == 0) {
    size_t start = 0, end = recv.slen;
    if (strcmp(name, "lstrip") == 0) {
      while (start < end && isspace((unsigned char)recv.s[start])) start++;
    } else {
      while (end > start && isspace((unsigned char)recv.s[end - 1])) end--;
    }
    return rs_strn(recv.s + start, end - start);
  }
  if (strcmp(name, "upper") == 0) return rs_string_map(recv, 0);
  if (strcmp(name, "lower") == 0) return rs_string_map(recv, 1);
  {
    RsBuf b;
    buf_init(&b);
    buf_puts(&b, "undefined method `");
    buf_puts(&b, name);
    buf_puts(&b, "' for ");
    buf_puts(&b, rs_type_name(recv));
    rs_throw_value(rs_str(b.data ? b.data : "undefined method"));
  }
  return rs_nil();
}

static RsValue *rs_globals;
static int rs_globals_count;
static RsValue rs_args_list;

static void rs_init_globals(int argc, char **argv) {
  RsList *args_list = rs_list_new();
  int i;
  rs_env_init();
  rs_stack_mark(rs_main_stack_margin);
  for (i = 1; i < argc; i++) rs_list_push(args_list, rs_str(argv[i]));
  rs_args_list = rs_list_val(args_list);
#ifdef _WIN32
  {
    char *env_block = GetEnvironmentStringsA();
    rs_globals[1] = rs_dict_val(rs_dict_new());
    if (env_block) {
      char *p = env_block;
      while (*p) {
        char *eq = strchr(p, '=');
        if (eq) {
          RsValue key = rs_strn(p, (size_t)(eq - p));
          rs_dict_set(rs_globals[1].dict, key, rs_str(eq + 1));
        }
        p += strlen(p) + 1;
      }
      FreeEnvironmentStringsA(env_block);
    }
  }
#else
  extern char **environ;
  rs_globals[1] = rs_dict_val(rs_dict_new());
  for (i = 0; environ[i]; i++) {
    char *eq = strchr(environ[i], '=');
    if (eq) {
      RsValue key = rs_strn(environ[i], (size_t)(eq - environ[i]));
      rs_dict_set(rs_globals[1].dict, key, rs_str(eq + 1));
    }
  }
#endif
}

static RsValue rs_get_global(int idx) {
  if (idx < 0 || idx >= rs_globals_count) return rs_nil();
  return rs_globals[idx];
}

static void rs_set_global(int idx, RsValue v) {
  if (idx < 0 || idx >= rs_globals_count) return;
  rs_globals[idx] = v;
}

static void rs_noop(void) {}
