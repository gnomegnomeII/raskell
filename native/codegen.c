#include "raskell.h"
#include "runtime_embed.h"
#include <stdarg.h>
#if defined(__linux__)
#include <unistd.h>
#endif

typedef struct {
  char *data;
  size_t len;
  size_t cap;
} StrBuf;

static void sb_init(StrBuf *b) { memset(b, 0, sizeof(*b)); }

static void sb_grow(StrBuf *b, size_t extra) {
  if (b->len + extra + 1 > b->cap) {
    size_t next = b->cap ? b->cap * 2 : 256;
    while (next < b->len + extra + 1) next *= 2;
    b->data = realloc(b->data, next);
    if (!b->data) { fputs("out of memory\n", stderr); exit(1); }
    b->cap = next;
  }
}

static void sb_puts(StrBuf *b, const char *s) {
  size_t n = strlen(s);
  sb_grow(b, n);
  memcpy(b->data + b->len, s, n + 1);
  b->len += n;
}

static void sb_putc(StrBuf *b, char c) {
  sb_grow(b, 1);
  b->data[b->len++] = c;
  b->data[b->len] = '\0';
}

static void sb_printf(StrBuf *b, const char *fmt, ...) {
  char tmp[1024];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(tmp, sizeof(tmp), fmt, ap);
  va_end(ap);
  sb_puts(b, tmp);
}

static void *gmalloc(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static void *grealloc(void *ptr, size_t n) {
  void *p = realloc(ptr, n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static char *gstrdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *copy = gmalloc(n);
  memcpy(copy, s, n);
  return copy;
}

static char *gstrndup(const char *s, size_t n) {
  char *copy = gmalloc(n + 1);
  memcpy(copy, s, n);
  copy[n] = '\0';
  return copy;
}

extern int raskell_parser_units_parsed(void);
extern const char *raskell_parser_unit_source(int idx);

static char **unit_paths = NULL;
static int unit_path_count = 0;

static char *cg_read_entire_file(const char *path) {
  FILE *f = fopen(path, "rb");
  size_t cap = 16384, len = 0, n;
  char *buf;
  if (!f) return NULL;
  buf = gmalloc(cap);
  for (;;) {
    if (len + 4096 + 1 > cap) { cap *= 2; buf = grealloc(buf, cap); }
    n = fread(buf + len, 1, 4096, f);
    if (n == 0) break;
    len += n;
  }
  fclose(f);
  buf[len] = '\0';
  return buf;
}

static int cg_file_exists(const char *path) {
  FILE *f = fopen(path, "rb");
  if (f) { fclose(f); return 1; }
  return 0;
}

static int cg_is_space_char(char c) { return c == ' ' || c == '\t' || c == '\r'; }

static const char *cg_trim_left(const char *s) {
  while (cg_is_space_char(*s)) s++;
  return s;
}

static int cg_is_import_char(int c) {
  return isalnum((unsigned char)c) || c == '_' || c == '.' || c == '/' || c == '-';
}

static char *cg_path_dirname(const char *path) {
  const char *slash = strrchr(path, '/');
#ifdef _WIN32
  const char *back = strrchr(path, '\\');
  if (!slash || (back && back > slash)) slash = back;
#endif
  if (!slash) return gstrdup(".");
  if (slash == path) return gstrndup(path, 1);
  return gstrndup(path, (size_t)(slash - path));
}

static char *cg_path_join(const char *a, const char *b) {
  size_t na = strlen(a), nb = strlen(b);
  char *out = gmalloc(na + nb + 2);
  int need_sep = na > 0 && a[na - 1] != '/' && a[na - 1] != '\\';
  memcpy(out, a, na);
  if (need_sep) out[na++] = '/';
  memcpy(out + na, b, nb + 1);
  return out;
}

static char *cg_normalize_path(const char *path) {
  char *out;
  char **parts = NULL;
  int nparts = 0, cap = 0, i;
  int absolute = (path[0] == '/');
  const char *p = path;
  size_t total = 1;
  while (*p) {
    const char *start;
    size_t tlen;
    if (*p == '/' || *p == '\\') { p++; continue; }
    start = p;
    while (*p && *p != '/' && *p != '\\') p++;
    tlen = (size_t)(p - start);
    if (tlen == 1 && start[0] == '.') {
    } else if (tlen == 2 && start[0] == '.' && start[1] == '.') {
      if (nparts > 0 && strcmp(parts[nparts - 1], "..") != 0) nparts--;
      else if (!absolute) {
        if (nparts >= cap) { cap = cap ? cap * 2 : 16; parts = grealloc(parts, sizeof(char *) * (size_t)cap); }
        parts[nparts++] = gstrndup(start, tlen);
      }
    } else {
      if (nparts >= cap) { cap = cap ? cap * 2 : 16; parts = grealloc(parts, sizeof(char *) * (size_t)cap); }
      parts[nparts++] = gstrndup(start, tlen);
    }
  }
  for (i = 0; i < nparts; i++) total += strlen(parts[i]) + 1;
  out = gmalloc(total + 1);
  out[0] = '\0';
  if (absolute) strcat(out, "/");
  for (i = 0; i < nparts; i++) {
    if (i) strcat(out, "/");
    strcat(out, parts[i]);
  }
  if (nparts == 0 && !absolute) strcat(out, ".");
  for (i = 0; i < nparts; i++) free(parts[i]);
  free(parts);
  return out;
}

static char *cg_strip_directive_lines(const char *source) {
  size_t cap = strlen(source) + 1;
  char *out = gmalloc(cap);
  size_t len = 0;
  const char *p = source;
  out[0] = '\0';
  while (*p) {
    const char *line_end = strchr(p, '\n');
    size_t line_len = line_end ? (size_t)(line_end - p) : strlen(p);
    const char *t = cg_trim_left(p);
    if (!(strncmp(t, "module ", 7) == 0 || strncmp(t, "import ", 7) == 0)) {
      memcpy(out + len, p, line_len);
      len += line_len;
      out[len] = '\n';
      len++;
      out[len] = '\0';
    }
    if (!line_end) break;
    p = line_end + 1;
  }
  return out;
}

static void cg_collect_imports(const char *source, char ***imports_out, int *count_out) {
  char **imports = NULL;
  int n = 0;
  const char *p = source;
  while (*p) {
    const char *line_end = strchr(p, '\n');
    const char *t = cg_trim_left(p);
    if (strncmp(t, "import ", 7) == 0) {
      const char *q = t + 7;
      while (cg_is_space_char(*q)) q++;
      const char *start = q;
      while (cg_is_import_char((unsigned char)*q)) q++;
      if (q > start) {
        imports = grealloc(imports, sizeof(char *) * (size_t)(n + 1));
        imports[n++] = gstrndup(start, (size_t)(q - start));
      }
    }
    if (!line_end) break;
    p = line_end + 1;
  }
  *imports_out = imports;
  *count_out = n;
}

static char *cg_resolve_import_path(const char *from_dir, const char *name) {
  char *candidates[8];
  int nc = 0, i;
  const char *exts[] = {".rhs", ".rk", NULL};
  char with_ext[1024];
  if (strstr(name, ".rhs") || strstr(name, ".rk")) {
    candidates[nc++] = cg_path_join(from_dir, name);
  } else {
    int e;
    for (e = 0; exts[e]; e++) {
      snprintf(with_ext, sizeof(with_ext), "%s%s", name, exts[e]);
      candidates[nc++] = cg_path_join(from_dir, with_ext);
    }
    {
      char buf[1024];
      snprintf(buf, sizeof(buf), "%s/Main.rhs", name);
      candidates[nc++] = cg_path_join(from_dir, buf);
      snprintf(buf, sizeof(buf), "%s/mod.rhs", name);
      candidates[nc++] = cg_path_join(from_dir, buf);
    }
  }
  for (i = 0; i < nc; i++) {
    if (cg_file_exists(candidates[i])) {
      char *norm = cg_normalize_path(candidates[i]);
      int j;
      for (j = 0; j < nc; j++) free(candidates[j]);
      return norm;
    }
  }
  for (i = 0; i < nc; i++) free(candidates[i]);
  return NULL;
}

typedef struct {
  char **paths;
  int len;
  int cap;
} UnitPathList;

static char **cg_seen_paths = NULL;
static int cg_seen_count = 0;
static int cg_seen_cap = 0;

static int **unit_line_maps = NULL;
static int *unit_line_map_lens = NULL;

static int *cg_build_line_map(const char *source, int *out_len) {
  int cap = 0, len = 0;
  int *map = NULL;
  int orig_idx = 0;
  const char *p = source;
  while (*p) {
    const char *line_end = strchr(p, '\n');
    const char *t = cg_trim_left(p);
    orig_idx++;
    if (!(strncmp(t, "module ", 7) == 0 || strncmp(t, "import ", 7) == 0)) {
      if (len >= cap) { cap = cap ? cap * 2 : 64; map = grealloc(map, sizeof(int) * (size_t)cap); }
      map[len] = orig_idx;
      len++;
    }
    if (!line_end) break;
    p = line_end + 1;
  }
  *out_len = len;
  return map;
}

static int remap_line(int unit, int line) {
  int *map;
  int len;
  int orig;
  if (unit < 0 || unit >= unit_path_count) return line;
  map = unit_line_maps[unit];
  len = unit_line_map_lens[unit];
  if (!map || line < 1 || line > len) return line;
  orig = map[line - 1];
  return orig > 0 ? orig : line;
}

static int cg_unit_seen(const char *normalized) {
  int i;
  for (i = 0; i < cg_seen_count; i++) if (strcmp(cg_seen_paths[i], normalized) == 0) return 1;
  if (cg_seen_count >= cg_seen_cap) {
    cg_seen_cap = cg_seen_cap ? cg_seen_cap * 2 : 16;
    cg_seen_paths = grealloc(cg_seen_paths, sizeof(char *) * (size_t)cg_seen_cap);
  }
  cg_seen_paths[cg_seen_count++] = gstrdup(normalized);
  return 0;
}

static int cg_load_module_recursive(const char *path, UnitPathList *out) {
  char *normalized = cg_normalize_path(path);
  char *source;
  char **imports = NULL;
  int nimports = 0, i;
  char *dir;
  int ok;
  if (cg_unit_seen(normalized)) { free(normalized); return 1; }
  source = cg_read_entire_file(path);
  if (!source) { free(normalized); return 0; }
  cg_collect_imports(source, &imports, &nimports);
  dir = cg_path_dirname(path);
  ok = 1;
  for (i = 0; i < nimports; i++) {
    char *resolved = cg_resolve_import_path(dir, imports[i]);
    if (!resolved || !cg_load_module_recursive(resolved, out)) ok = 0;
    free(resolved);
    if (!ok) break;
  }
  for (i = 0; i < nimports; i++) free(imports[i]);
  free(imports);
  free(dir);
  free(source);
  if (!ok) { free(normalized); return 0; }
  if (out->len >= out->cap) {
    out->cap = out->cap ? out->cap * 2 : 16;
    out->paths = grealloc(out->paths, sizeof(char *) * (size_t)out->cap);
  }
  out->paths[out->len++] = normalized;
  return 1;
}

static char **cg_read_cmdline(int *argc_out) {
#if defined(__linux__)
  FILE *f = fopen("/proc/self/cmdline", "rb");
  static char buf[65536];
  size_t n;
  char **argv;
  int argc = 0, cap = 64;
  if (!f) return NULL;
  n = fread(buf, 1, sizeof(buf) - 1, f);
  fclose(f);
  buf[n] = '\0';
  argv = gmalloc(sizeof(char *) * (size_t)cap);
  {
    size_t i = 0;
    while (i < n) {
      size_t start = i;
      while (i < n && buf[i] != '\0') i++;
      if (i > start) {
        if (argc >= cap) { cap *= 2; argv = grealloc(argv, sizeof(char *) * (size_t)cap); }
        argv[argc++] = gstrndup(buf + start, i - start);
      }
      i++;
    }
  }
  *argc_out = argc;
  return argv;
#else
  (void)argc_out;
  return NULL;
#endif
}

static char *cg_exe_path(void) {
#if defined(__linux__)
  char buf[4096];
  ssize_t n = readlink("/proc/self/exe", buf, sizeof(buf) - 1);
  if (n <= 0) return NULL;
  buf[n] = '\0';
  return cg_normalize_path(buf);
#else
  return NULL;
#endif
}

static char **cg_extract_inputs(char **argv, int argc, const char *exe_path, int *ninputs_out) {
  char **inputs = NULL;
  int n = 0, i = 1;
  while (i < argc) {
    const char *arg = argv[i];
    if (strcmp(arg, "--help") == 0 || strcmp(arg, "-h") == 0 ||
        strcmp(arg, "--version") == 0 || strcmp(arg, "-v") == 0) return NULL;
    if (strcmp(arg, "--target") == 0 || strcmp(arg, "--arch") == 0 ||
        strcmp(arg, "--cc") == 0 || strcmp(arg, "-o") == 0) {
      i += 2;
      continue;
    }
    if (strcmp(arg, "--emit-c") == 0 || strcmp(arg, "--keep-c") == 0) { i++; continue; }
    if (arg[0] == '-' && arg[1] != '\0') return NULL;
    if (exe_path && strcmp(cg_normalize_path(arg), exe_path) == 0) { i++; continue; }
    inputs = grealloc(inputs, sizeof(char *) * (size_t)(n + 1));
    inputs[n++] = gstrdup(arg);
    i++;
  }
  *ninputs_out = n;
  return inputs;
}

static void cg_add_unit_path(const char *path) {
  static int cap = 0;
  if (unit_path_count >= cap) {
    cap = cap ? cap * 2 : 16;
    unit_paths = grealloc(unit_paths, sizeof(char *) * (size_t)cap);
  }
  unit_paths[unit_path_count++] = gstrdup(path);
}

static void build_unit_paths(void) {
  int expected = raskell_parser_units_parsed();
  int i;
  int ok = 0;
  UnitPathList list;
  memset(&list, 0, sizeof(list));
  if (expected <= 0) expected = 1;
  unit_line_maps = gmalloc(sizeof(int *) * (size_t)expected);
  unit_line_map_lens = gmalloc(sizeof(int) * (size_t)expected);
  memset(unit_line_maps, 0, sizeof(int *) * (size_t)expected);
  memset(unit_line_map_lens, 0, sizeof(int) * (size_t)expected);
  {
    int argc = 0;
    char **argv = cg_read_cmdline(&argc);
    if (argv && argc > 0) {
      int ninputs = 0;
      char *exe_path = cg_exe_path();
      char **inputs = cg_extract_inputs(argv, argc, exe_path, &ninputs);
      free(exe_path);
      if (inputs) {
        ok = 1;
        for (i = 0; i < ninputs && ok; i++) ok = cg_load_module_recursive(inputs[i], &list);
        if (ok && list.len + 1 != expected) ok = 0;
        if (ok) {
          for (i = 0; i < list.len && ok; i++) {
            const char *actual = raskell_parser_unit_source(i + 1);
            char *file_src;
            char *stripped;
            int map_len = 0;
            int *map;
            if (!actual) { ok = 0; break; }
            file_src = cg_read_entire_file(list.paths[i]);
            if (!file_src) { ok = 0; break; }
            stripped = cg_strip_directive_lines(file_src);
            if (strcmp(stripped, actual) != 0) { ok = 0; free(stripped); free(file_src); break; }
            free(stripped);
            map = cg_build_line_map(file_src, &map_len);
            unit_line_maps[i + 1] = map;
            unit_line_map_lens[i + 1] = map_len;
            free(file_src);
          }
        }
      }
      for (i = 0; i < ninputs; i++) free(inputs[i]);
      free(inputs);
      for (i = 0; i < argc; i++) free(argv[i]);
      free(argv);
    }
  }
  cg_add_unit_path("<prelude>");
  if (ok) {
    for (i = 0; i < list.len; i++) cg_add_unit_path(list.paths[i]);
    for (i = 0; i < list.len; i++) free(list.paths[i]);
  } else {
    for (i = 1; i < expected; i++) {
      char buf[32];
      snprintf(buf, sizeof(buf), "<unit %d>", i);
      cg_add_unit_path(buf);
    }
  }
  free(list.paths);
}

static const char *unit_path_for(int idx) {
  if (idx >= 0 && idx < unit_path_count) return unit_paths[idx];
  return "<unit ?>";
}

typedef struct {
  char **items;
  int len;
  int cap;
} NameList;

static void names_init(NameList *list) { memset(list, 0, sizeof(*list)); }

static int names_contains(NameList *list, const char *name) {
  int i;
  for (i = 0; i < list->len; i++) if (strcmp(list->items[i], name) == 0) return 1;
  return 0;
}

static void names_add(NameList *list, const char *name) {
  if (names_contains(list, name)) return;
  if (list->len >= list->cap) {
    list->cap = list->cap ? list->cap * 2 : 16;
    list->items = grealloc(list->items, sizeof(char *) * list->cap);
  }
  list->items[list->len++] = gstrdup(name);
}

static void names_remove(NameList *list, const char *name) {
  int i, j = 0;
  for (i = 0; i < list->len; i++) {
    if (strcmp(list->items[i], name) != 0) list->items[j++] = list->items[i];
  }
  list->len = j;
}

static NameList names_copy(NameList *src) {
  NameList out;
  int i;
  names_init(&out);
  for (i = 0; i < src->len; i++) names_add(&out, src->items[i]);
  return out;
}

static void names_add_pattern_vars(NameList *list, Pattern *pat) {
  int i;
  if (!pat) return;
  if (pat->kind == PAT_VAR && pat->name) names_add(list, pat->name);
  for (i = 0; i < pat->nsubs; i++) names_add_pattern_vars(list, pat->subs[i]);
}

static void names_from_patterns(NameList *list, Pattern **pats, int npats) {
  int i;
  for (i = 0; i < npats; i++) names_add_pattern_vars(list, pats[i]);
}

static void collect_free_expr(Node *e, NameList *out);

static void collect_free_clause(Clause *c, NameList *out) {
  NameList bound;
  int i;
  names_init(&bound);
  for (i = 0; i < c->npats; i++) names_add_pattern_vars(&bound, c->pats[i]);
  NameList body_free;
  names_init(&body_free);
  collect_free_expr(c->body, &body_free);
  if (c->guard) collect_free_expr(c->guard, &body_free);
  for (i = 0; i < body_free.len; i++) {
    if (!names_contains(&bound, body_free.items[i])) names_add(out, body_free.items[i]);
  }
}

static void collect_free_expr(Node *e, NameList *out) {
  int i;
  if (!e) return;
  switch (e->kind) {
    case EX_VAR: names_add(out, e->text); return;
    case EX_LAMBDA: {
      NameList inner;
      names_init(&inner);
      collect_free_expr(e->kids[0], &inner);
      NameList bound;
      names_init(&bound);
      names_from_patterns(&bound, e->pats, e->npats);
      for (i = 0; i < inner.len; i++) if (!names_contains(&bound, inner.items[i])) names_add(out, inner.items[i]);
      return;
    }
    case EX_LET: case EX_LETREC: {
      NameList names;
      names_init(&names);
      for (i = 0; i < e->nbinds; i++) names_add(&names, e->binds[i]->name);
      for (i = 0; i < e->nbinds; i++) {
        int j;
        for (j = 0; j < e->binds[i]->nclauses; j++) collect_free_clause(e->binds[i]->clauses[j], out);
      }
      {
        NameList body_free;
        names_init(&body_free);
        collect_free_expr(e->kids[0], &body_free);
        for (i = 0; i < body_free.len; i++) if (!names_contains(&names, body_free.items[i])) names_add(out, body_free.items[i]);
      }
      return;
    }
    case EX_CASE: {
      collect_free_expr(e->kids[0], out);
      for (i = 0; i < e->nalts; i++) {
        NameList bound;
        names_init(&bound);
        names_from_patterns(&bound, e->alts[i]->pats, e->alts[i]->npats);
        NameList alt_free;
        names_init(&alt_free);
        collect_free_expr(e->alts[i]->body, &alt_free);
        if (e->alts[i]->guard) collect_free_expr(e->alts[i]->guard, &alt_free);
        int j;
        for (j = 0; j < alt_free.len; j++) if (!names_contains(&bound, alt_free.items[j])) names_add(out, alt_free.items[j]);
      }
      return;
    }
    case EX_COMP: {
      NameList bound;
      names_init(&bound);
      for (i = 0; i < e->ngens; i++) {
        Gen *g = e->gens[i];
        NameList src_free;
        names_init(&src_free);
        collect_free_expr(g->expr, &src_free);
        int j;
        for (j = 0; j < src_free.len; j++) if (!names_contains(&bound, src_free.items[j])) names_add(out, src_free.items[j]);
        if (!g->is_guard) names_add_pattern_vars(&bound, g->pat);
      }
      {
        NameList body_free;
        names_init(&body_free);
        collect_free_expr(e->kids[0], &body_free);
        for (i = 0; i < body_free.len; i++) if (!names_contains(&bound, body_free.items[i])) names_add(out, body_free.items[i]);
      }
      return;
    }
    case EX_FOR: {
      collect_free_expr(e->kids[0], out);
      NameList bound;
      names_init(&bound);
      names_from_patterns(&bound, e->pats, e->npats);
      NameList body_free;
      names_init(&body_free);
      collect_free_expr(e->kids[1], &body_free);
      for (i = 0; i < body_free.len; i++) if (!names_contains(&bound, body_free.items[i])) names_add(out, body_free.items[i]);
      return;
    }
    case EX_BINDSTMT: {
      for (i = 0; i < e->binds[0]->nclauses; i++) {
        NameList one;
        names_init(&one);
        collect_free_clause(e->binds[0]->clauses[i], &one);
        int j;
        for (j = 0; j < one.len; j++) if (strcmp(one.items[j], e->binds[0]->name) != 0) names_add(out, one.items[j]);
      }
      return;
    }
    case EX_ASSIGN: case EX_SET:
      names_add(out, e->text);
      collect_free_expr(e->kids[0], out);
      return;
    case EX_OPASSIGN:
      names_add(out, e->text);
      collect_free_expr(e->kids[0], out);
      return;
    default:
      for (i = 0; i < e->nkids; i++) collect_free_expr(e->kids[i], out);
      for (i = 0; i < e->nbinds; i++) {
        int j;
        for (j = 0; j < e->binds[i]->nclauses; j++) collect_free_clause(e->binds[i]->clauses[j], out);
      }
      for (i = 0; i < e->nalts; i++) {
        collect_free_expr(e->alts[i]->body, out);
        if (e->alts[i]->guard) collect_free_expr(e->alts[i]->guard, out);
      }
      for (i = 0; i < e->ngens; i++) collect_free_expr(e->gens[i]->expr, out);
      return;
  }
}

static void collect_boxed_expr(Node *e, NameList bound, NameList *boxed);

static void collect_boxed_clause(Clause *c, NameList bound, NameList *boxed) {
  NameList inner = names_copy(&bound);
  names_from_patterns(&inner, c->pats, c->npats);
  collect_boxed_expr(c->body, inner, boxed);
  if (c->guard) collect_boxed_expr(c->guard, inner, boxed);
}

static void collect_boxed_expr(Node *e, NameList bound, NameList *boxed) {
  int i;
  if (!e) return;
  switch (e->kind) {
    case EX_LAMBDA: {
      NameList free_vars;
      names_init(&free_vars);
      collect_free_expr(e, &free_vars);
      for (i = 0; i < free_vars.len; i++) {
        if (names_contains(&bound, free_vars.items[i])) names_add(boxed, free_vars.items[i]);
      }
      NameList inner = names_copy(&bound);
      names_from_patterns(&inner, e->pats, e->npats);
      collect_boxed_expr(e->kids[0], inner, boxed);
      return;
    }
    case EX_LET: case EX_LETREC: {
      NameList inner = names_copy(&bound);
      for (i = 0; i < e->nbinds; i++) names_add(&inner, e->binds[i]->name);
      for (i = 0; i < e->nbinds; i++) {
        int j;
        for (j = 0; j < e->binds[i]->nclauses; j++) collect_boxed_clause(e->binds[i]->clauses[j], inner, boxed);
      }
      collect_boxed_expr(e->kids[0], inner, boxed);
      return;
    }
    case EX_BINDSTMT: {
      NameList inner = names_copy(&bound);
      names_add(&inner, e->binds[0]->name);
      for (i = 0; i < e->binds[0]->nclauses; i++) collect_boxed_clause(e->binds[0]->clauses[i], inner, boxed);
      return;
    }
    case EX_CASE: {
      collect_boxed_expr(e->kids[0], bound, boxed);
      for (i = 0; i < e->nalts; i++) collect_boxed_clause(e->alts[i], bound, boxed);
      return;
    }
    case EX_COMP: {
      NameList current = names_copy(&bound);
      for (i = 0; i < e->ngens; i++) {
        collect_boxed_expr(e->gens[i]->expr, current, boxed);
        if (!e->gens[i]->is_guard) names_add_pattern_vars(&current, e->gens[i]->pat);
      }
      collect_boxed_expr(e->kids[0], current, boxed);
      return;
    }
    case EX_FOR: {
      collect_boxed_expr(e->kids[0], bound, boxed);
      NameList inner = names_copy(&bound);
      names_from_patterns(&inner, e->pats, e->npats);
      collect_boxed_expr(e->kids[1], inner, boxed);
      return;
    }
    case EX_SEQ: {
      NameList current = names_copy(&bound);
      for (i = 0; i < e->nkids; i++) {
        collect_boxed_expr(e->kids[i], current, boxed);
        if (e->kids[i]->kind == EX_BINDSTMT) names_add(&current, e->kids[i]->binds[0]->name);
        if (e->kids[i]->kind == EX_VARDECL || e->kids[i]->kind == EX_VARMUT) names_add(&current, e->kids[i]->text);
      }
      return;
    }
    default:
      for (i = 0; i < e->nkids; i++) collect_boxed_expr(e->kids[i], bound, boxed);
      for (i = 0; i < e->nbinds; i++) {
        int j;
        for (j = 0; j < e->binds[i]->nclauses; j++) collect_boxed_clause(e->binds[i]->clauses[j], bound, boxed);
      }
      for (i = 0; i < e->nalts; i++) collect_boxed_clause(e->alts[i], bound, boxed);
      for (i = 0; i < e->ngens; i++) collect_boxed_expr(e->gens[i]->expr, bound, boxed);
      return;
  }
}

typedef enum { VAR_LOCAL, VAR_CAPTURE, VAR_GLOBAL, VAR_FUNC, VAR_BUILTIN } VarKind;

typedef struct {
  char *name;
  VarKind kind;
  char *cname;
  int index;
  int boxed;
} VarInfo;

typedef struct {
  VarInfo *items;
  int len;
  int cap;
} Env;

typedef struct GenFn GenFn;
struct GenFn {
  int id;
  char *name;
  Clause **clauses;
  int nclauses;
  int arity;
  char **cap_names;
  int *cap_boxed;
  int ncaps;
  char *body_text;
  int line;
  int unit;
};

typedef struct {
  char *name;
  int index;
} GlobalInfo;

typedef struct {
  char *name;
  int fn_id;
  int is_class;
} FuncInfo;

static GenFn *gen_fns;
static int gen_fn_count;
static int gen_fn_cap;
static GlobalInfo *gen_globals;
static int gen_global_count;
static int gen_global_cap;
static FuncInfo *gen_funcs;
static int gen_func_count;
static int gen_func_cap;

typedef struct {
  StrBuf *out;
  Env *env;
  NameList boxed;
  int temp_counter;
  int loop_depth;
  int current_fn;
  int is_main;
  char *fn_name;
  int unit;
} GenCtx;

static void env_init(Env *env) { memset(env, 0, sizeof(*env)); }

static void env_push(Env *env, VarInfo info) {
  if (env->len >= env->cap) {
    env->cap = env->cap ? env->cap * 2 : 32;
    env->items = grealloc(env->items, sizeof(VarInfo) * env->cap);
  }
  env->items[env->len++] = info;
}

static VarInfo *env_lookup(Env *env, const char *name) {
  int i;
  for (i = env->len - 1; i >= 0; i--) {
    if (strcmp(env->items[i].name, name) == 0) return &env->items[i];
  }
  return NULL;
}

static void sb_puts_newline(StrBuf *b, const char *s) {
  sb_puts(b, s);
  sb_putc(b, '\n');
}

static void gen_out(GenCtx *ctx, const char *s) { sb_puts(ctx->out, s); }

static void gen_printf(GenCtx *ctx, const char *fmt, ...) {
  char tmp[2048];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(tmp, sizeof(tmp), fmt, ap);
  va_end(ap);
  sb_puts(ctx->out, tmp);
}

static void gen_line_directive(GenCtx *ctx, int line) {
  const char *path = unit_path_for(ctx->unit);
  const char *p;
  char num[24];
  if (line <= 0) return;
  line = remap_line(ctx->unit, line);
  if (line <= 0) return;
  snprintf(num, sizeof(num), "%d", line);
  sb_puts(ctx->out, "#line ");
  sb_puts(ctx->out, num);
  sb_puts(ctx->out, " \"");
  for (p = path; *p; p++) {
    if (*p == '"' || *p == '\\') sb_putc(ctx->out, '\\');
    sb_putc(ctx->out, *p);
  }
  sb_puts(ctx->out, "\"\n");
}

static char *new_temp_name(GenCtx *ctx, const char *prefix) {
  char buf[64];
  snprintf(buf, sizeof(buf), "%s%d", prefix, ctx->temp_counter++);
  return gstrdup(buf);
}

static char *sanitize_name(const char *name) {
  size_t n = strlen(name);
  char *out = gmalloc(n + 1);
  size_t i;
  for (i = 0; i < n; i++) {
    unsigned char c = (unsigned char)name[i];
    out[i] = (isalnum(c) || c == '_') ? (char)c : '_';
  }
  out[n] = '\0';
  if (out[0] && isdigit((unsigned char)out[0])) {
    char *prefixed = gmalloc(n + 2);
    prefixed[0] = '_';
    memcpy(prefixed + 1, out, n + 1);
    free(out);
    return prefixed;
  }
  return out;
}

static char *fresh_local_name(GenCtx *ctx, const char *name) {
  char *clean = sanitize_name(name);
  char buf[256];
  snprintf(buf, sizeof(buf), "lv_%s_%d", clean, ctx->temp_counter++);
  free(clean);
  return gstrdup(buf);
}

static int ensure_global(const char *name) {
  int i;
  for (i = 0; i < gen_global_count; i++) {
    if (strcmp(gen_globals[i].name, name) == 0) return gen_globals[i].index;
  }
  if (gen_global_count >= gen_global_cap) {
    gen_global_cap = gen_global_cap ? gen_global_cap * 2 : 32;
    gen_globals = grealloc(gen_globals, sizeof(GlobalInfo) * gen_global_cap);
  }
  gen_globals[gen_global_count].name = gstrdup(name);
  gen_globals[gen_global_count].index = gen_global_count;
  gen_global_count++;
  return gen_global_count - 1;
}

static FuncInfo *find_func_info(const char *name) {
  int i;
  for (i = 0; i < gen_func_count; i++) if (strcmp(gen_funcs[i].name, name) == 0) return &gen_funcs[i];
  return NULL;
}

static int register_func(const char *name, int fn_id, int is_class) {
  FuncInfo *info = find_func_info(name);
  if (info) return info->fn_id;
  if (gen_func_count >= gen_func_cap) {
    gen_func_cap = gen_func_cap ? gen_func_cap * 2 : 32;
    gen_funcs = grealloc(gen_funcs, sizeof(FuncInfo) * gen_func_cap);
  }
  gen_funcs[gen_func_count].name = gstrdup(name);
  gen_funcs[gen_func_count].fn_id = fn_id;
  gen_funcs[gen_func_count].is_class = is_class;
  gen_func_count++;
  return fn_id;
}

static int gen_new_fn(const char *name, Clause **clauses, int nclauses, int arity, char **cap_names, int *cap_boxed, int ncaps) {
  GenFn *fn;
  int id;
  if (gen_fn_count >= gen_fn_cap) {
    gen_fn_cap = gen_fn_cap ? gen_fn_cap * 2 : 32;
    gen_fns = grealloc(gen_fns, sizeof(GenFn) * gen_fn_cap);
  }
  id = gen_fn_count++;
  fn = &gen_fns[id];
  memset(fn, 0, sizeof(*fn));
  fn->id = id;
  fn->name = gstrdup(name ? name : "<lambda>");
  fn->clauses = clauses;
  fn->nclauses = nclauses;
  fn->arity = arity;
  fn->cap_names = cap_names;
  fn->cap_boxed = cap_boxed;
  fn->ncaps = ncaps;
  return id;
}

static const char *builtin_names_table[] = {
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
  "str_from_bytes", "bytes_from_str", "int_to_digits", "digits_to_int", "str_pad_num", NULL
};

static int is_builtin_name(const char *name) {
  int i;
  for (i = 0; builtin_names_table[i]; i++) if (strcmp(builtin_names_table[i], name) == 0) return 1;
  return 0;
}

static void gen_c_string_literal(StrBuf *b, const char *s) {
  sb_putc(b, '"');
  const unsigned char *p = (const unsigned char *)s;
  while (*p) {
    unsigned char c = *p++;
    if (c == '"') sb_puts(b, "\\\"");
    else if (c == '\\') sb_puts(b, "\\\\");
    else if (c == '\n') sb_puts(b, "\\n");
    else if (c == '\t') sb_puts(b, "\\t");
    else if (c == '\r') sb_puts(b, "\\r");
    else if (c < 32 || c >= 127) sb_printf(b, "\\%03o", c);
    else sb_putc(b, (char)c);
  }
  sb_putc(b, '"');
}

static void gen_expr(GenCtx *ctx, Node *e, const char *target);
static void gen_stmt_seq(GenCtx *ctx, Node **stmts, int n, const char *target);
static int gen_closure_value(GenCtx *ctx, Clause **clauses, int nclauses, const char *name, const char *target);
static int is_function_bind(Bind *b);

static void gen_to_temp(GenCtx *ctx, Node *e, char **out_temp) {
  char *t = new_temp_name(ctx, "tmp");
  gen_printf(ctx, "RsValue %s = rs_nil();\n", t);
  gen_expr(ctx, e, t);
  *out_temp = t;
}

static char *load_expr_for_var(VarInfo *info) {
  char buf[512];
  if (info->kind == VAR_LOCAL) {
    if (info->boxed) snprintf(buf, sizeof(buf), "%s->value", info->cname);
    else snprintf(buf, sizeof(buf), "%s", info->cname);
  } else if (info->kind == VAR_CAPTURE) {
    if (info->boxed) snprintf(buf, sizeof(buf), "closure->caps[%d].cell->value", info->index);
    else snprintf(buf, sizeof(buf), "closure->caps[%d]", info->index);
  } else if (info->kind == VAR_GLOBAL) {
    snprintf(buf, sizeof(buf), "rs_globals[%d]", info->index);
  } else if (info->kind == VAR_FUNC) {
    snprintf(buf, sizeof(buf), "rs_make_func(%d, NULL, 0)", info->index);
  } else {
    snprintf(buf, sizeof(buf), "rs_make_builtin(\"%s\")", info->cname);
  }
  return gstrdup(buf);
}

static int resolve_var(GenCtx *ctx, const char *name, VarInfo *out) {
  VarInfo *local = env_lookup(ctx->env, name);
  int i;
  if (local) { *out = *local; return 1; }
  for (i = 0; i < gen_global_count; i++) {
    if (strcmp(gen_globals[i].name, name) == 0) {
      out->name = gstrdup(name); out->kind = VAR_GLOBAL; out->cname = NULL; out->index = gen_globals[i].index; out->boxed = 0;
      return 1;
    }
  }
  {
    FuncInfo *info = find_func_info(name);
    if (info) {
      out->name = gstrdup(name); out->kind = VAR_FUNC; out->cname = NULL; out->index = info->fn_id; out->boxed = 0;
      return 1;
    }
  }
  if (is_builtin_name(name)) {
    out->name = gstrdup(name); out->kind = VAR_BUILTIN; out->cname = gstrdup(name); out->index = 0; out->boxed = 0;
    return 1;
  }
  return 0;
}

static void gen_assign_to_var(GenCtx *ctx, VarInfo *info, const char *value_expr) {
  if (info->kind == VAR_LOCAL && info->boxed) gen_printf(ctx, "%s->value = %s;\n", info->cname, value_expr);
  else if (info->kind == VAR_LOCAL) gen_printf(ctx, "%s = %s;\n", info->cname, value_expr);
  else if (info->kind == VAR_CAPTURE && info->boxed) gen_printf(ctx, "closure->caps[%d].cell->value = %s;\n", info->index, value_expr);
  else if (info->kind == VAR_CAPTURE) gen_printf(ctx, "closure->caps[%d] = %s;\n", info->index, value_expr);
  else if (info->kind == VAR_GLOBAL) gen_printf(ctx, "rs_globals[%d] = %s;\n", info->index, value_expr);
  else {
    fprintf(stderr, "cannot assign to %s\n", info->name);
    exit(1);
  }
}

static char *gen_declare_local(GenCtx *ctx, const char *name, int boxed) {
  char *cname = fresh_local_name(ctx, name);
  if (boxed) gen_printf(ctx, "RsCell *%s = rs_cell_new(rs_nil());\n", cname);
  else gen_printf(ctx, "RsValue %s = rs_nil();\n", cname);
  VarInfo info;
  info.name = gstrdup(name);
  info.kind = VAR_LOCAL;
  info.cname = cname;
  info.index = 0;
  info.boxed = boxed;
  env_push(ctx->env, info);
  return cname;
}

static void gen_load_var(GenCtx *ctx, const char *name, const char *target) {
  VarInfo info;
  if (resolve_var(ctx, name, &info)) {
    char *expr = load_expr_for_var(&info);
    gen_printf(ctx, "%s = %s;\n", target, expr);
    free(expr);
    return;
  }
  if (env_lookup(ctx->env, "self")) {
    VarInfo self_info;
    char *self_expr;
    char *self_temp = new_temp_name(ctx, "selfv");
    if (!resolve_var(ctx, "self", &self_info)) { fprintf(stderr, "internal: self missing\n"); exit(1); }
    self_expr = load_expr_for_var(&self_info);
    gen_printf(ctx, "RsValue %s = %s;\n", self_temp, self_expr);
    free(self_expr);
    gen_printf(ctx, "%s = rs_method(%s, \"%s\", 0, NULL);\n", target, self_temp, name);
    return;
  }
  fprintf(stderr, "undefined variable: %s\n", name);
  exit(1);
}

static void pattern_vars_declare(GenCtx *ctx, Pattern **pats, int npats) {
  NameList names;
  int i;
  names_init(&names);
  for (i = 0; i < npats; i++) names_add_pattern_vars(&names, pats[i]);
  for (i = 0; i < names.len; i++) {
    int boxed = names_contains(&ctx->boxed, names.items[i]);
    (void)gen_declare_local(ctx, names.items[i], boxed);
  }
}

static void gen_pattern_binding(GenCtx *ctx, const char *scrut, Pattern *pat, const char *ok_var) {
  int i;
  switch (pat->kind) {
    case PAT_WILD:
      return;
    case PAT_VAR: {
      VarInfo *info = env_lookup(ctx->env, pat->name);
      if (!info) return;
      if (info->boxed) gen_printf(ctx, "if (%s) %s->value = %s;\n", ok_var, info->cname, scrut);
      else gen_printf(ctx, "if (%s) %s = %s;\n", ok_var, info->cname, scrut);
      return;
    }
    case PAT_INT: {
      char *tmp = new_temp_name(ctx, "lit");
      gen_printf(ctx, "if (%s) { RsValue %s = rs_int((int64_t)%lldLL); %s = rs_equal(%s, %s); }\n", ok_var, tmp, (long long)pat->ival, ok_var, scrut, tmp);
      return;
    }
    case PAT_FLOAT: {
      char *tmp = new_temp_name(ctx, "lit");
      gen_printf(ctx, "if (%s) { RsValue %s = rs_float(strtod(\"%.17g\", NULL)); %s = rs_equal(%s, %s); }\n", ok_var, tmp, pat->fval, ok_var, scrut, tmp);
      return;
    }
    case PAT_STR: {
      char *tmp = new_temp_name(ctx, "lit");
      gen_printf(ctx, "if (%s) { RsValue %s = rs_str(", ok_var, tmp);
      {
        StrBuf one;
        sb_init(&one);
        gen_c_string_literal(&one, pat->name ? pat->name : "");
        sb_puts(ctx->out, one.data);
        free(one.data);
      }
      gen_printf(ctx, "); %s = rs_equal(%s, %s); }\n", ok_var, scrut, tmp);
      return;
    }
    case PAT_SYM: {
      char *tmp = new_temp_name(ctx, "lit");
      gen_printf(ctx, "if (%s) { RsValue %s = rs_sym(\"%s\"); %s = rs_equal(%s, %s); }\n", ok_var, tmp, pat->name, ok_var, scrut, tmp);
      return;
    }
    case PAT_BOOL: {
      gen_printf(ctx, "if (%s) %s = rs_equal(%s, rs_bool(%d));\n", ok_var, ok_var, scrut, pat->bval);
      return;
    }
    case PAT_NIL:
      gen_printf(ctx, "if (%s) %s = (%s.tag == RS_NIL);\n", ok_var, ok_var, scrut);
      return;
    case PAT_LIST: {
      int has_rest = pat->nsubs > 0 && pat->subs[pat->nsubs - 1]->kind == PAT_REST;
      int fixed = has_rest ? pat->nsubs - 1 : pat->nsubs;
      if (has_rest) gen_printf(ctx, "if (%s) %s = (%s.tag == RS_LIST && %s.list->len >= %d);\n", ok_var, ok_var, scrut, scrut, fixed);
      else gen_printf(ctx, "if (%s) %s = (%s.tag == RS_LIST && %s.list->len == %d);\n", ok_var, ok_var, scrut, scrut, fixed);
      for (i = 0; i < fixed; i++) {
        char *elem = new_temp_name(ctx, "elem");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", elem);
        gen_printf(ctx, "if (%s && %s.list->len > %d) %s = %s.list->items[%d];\n", ok_var, scrut, i, elem, scrut, i);
        gen_pattern_binding(ctx, elem, pat->subs[i], ok_var);
      }
      if (has_rest) {
        char *rest_var = new_temp_name(ctx, "rest");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", rest_var);
        gen_printf(ctx, "if (%s) { RsList *rl = rs_list_new(); size_t ri; for (ri = %d; ri < %s.list->len; ri++) rs_list_push(rl, %s.list->items[ri]); %s = rs_list_val(rl); }\n", ok_var, fixed, scrut, scrut, rest_var);
        gen_pattern_binding(ctx, rest_var, pat->subs[pat->nsubs - 1]->subs[0], ok_var);
      }
      return;
    }
    case PAT_CONS: {
      char *head_tmp = new_temp_name(ctx, "head");
      char *tail_tmp = new_temp_name(ctx, "tail");
      gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", head_tmp, tail_tmp);
      gen_printf(ctx, "if (%s) %s = (%s.tag == RS_LIST && %s.list->len > 0);\n", ok_var, ok_var, scrut, scrut);
      gen_printf(ctx, "if (%s) %s = %s.list->items[0];\n", ok_var, head_tmp, scrut);
      gen_printf(ctx, "if (%s) { RsList *tl = rs_list_new(); size_t ti; for (ti = 1; ti < %s.list->len; ti++) rs_list_push(tl, %s.list->items[ti]); %s = rs_list_val(tl); }\n", ok_var, scrut, scrut, tail_tmp);
      gen_pattern_binding(ctx, head_tmp, pat->subs[0], ok_var);
      gen_pattern_binding(ctx, tail_tmp, pat->subs[1], ok_var);
      return;
    }
    case PAT_REST:
      gen_pattern_binding(ctx, scrut, pat->subs[0], ok_var);
      return;
    case PAT_RECORD: {
      for (i = 0; i < pat->nfields; i++) {
        char *elem = new_temp_name(ctx, "field");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", elem);
        gen_printf(ctx, "if (%s) %s = rs_index(%s, rs_sym(\"%s\"));\n", ok_var, elem, scrut, pat->fields[i]);
        gen_pattern_binding(ctx, elem, pat->subs[i], ok_var);
      }
      return;
    }
  }
}

static void generate_one_function(int fn_id);

static int clause_is_var_pattern_only(Clause *c) {
  int i;
  for (i = 0; i < c->npats; i++) if (c->pats[i]->kind != PAT_VAR) return 0;
  return 1;
}

static int bind_is_function(Bind *b) {
  int i;
  if (b->nclauses > 1) return 1;
  for (i = 0; i < b->nclauses; i++) {
    if (b->clauses[i]->npats > 0) return 1;
    if (b->clauses[i]->body->kind == EX_LAMBDA) return 1;
  }
  return 0;
}

static Clause **normalize_function_clauses(Bind *b, int *count) {
  if (b->nclauses == 1 && b->clauses[0]->npats == 0 && b->clauses[0]->body->kind == EX_LAMBDA) {
    Clause *c = b->clauses[0];
    Node *lam = c->body;
    Clause **arr = gmalloc(sizeof(Clause *));
    Clause *nc = gmalloc(sizeof(Clause));
    memset(nc, 0, sizeof(*nc));
    nc->pats = lam->pats;
    nc->npats = lam->npats;
    nc->body = lam->kids[0];
    nc->line = lam->line;
    arr[0] = nc;
    *count = 1;
    return arr;
  }
  *count = b->nclauses;
  return b->clauses;
}

static void compute_boxed_for_clauses(GenFn *fn, NameList *boxed) {
  NameList bound;
  int i;
  names_init(&bound);
  for (i = 0; i < fn->ncaps; i++) names_add(&bound, fn->cap_names[i]);
  for (i = 0; i < fn->nclauses; i++) {
    NameList inner = names_copy(&bound);
    names_from_patterns(&inner, fn->clauses[i]->pats, fn->clauses[i]->npats);
    collect_boxed_expr(fn->clauses[i]->body, inner, boxed);
    if (fn->clauses[i]->guard) collect_boxed_expr(fn->clauses[i]->guard, inner, boxed);
  }
}

static void generate_function_body(GenCtx *ctx, GenFn *fn_in) {
  GenFn local_copy = *fn_in;
  GenFn *fn = &local_copy;
  char *result = new_temp_name(ctx, "result");
  int i;
  gen_printf(ctx, "  RsValue %s = rs_nil();\n", result);
  if (fn->nclauses == 1 && clause_is_var_pattern_only(fn->clauses[0])) {
    Clause *c = fn->clauses[0];
    for (i = 0; i < fn->arity; i++) {
      const char *pname = c->pats[i]->name;
      int boxed = names_contains(&ctx->boxed, pname);
      char *cname = fresh_local_name(ctx, pname);
      if (boxed) gen_printf(ctx, "  RsCell *%s = rs_cell_new(args[%d]);\n", cname, i);
      else gen_printf(ctx, "  RsValue %s = args[%d];\n", cname, i);
      VarInfo info;
      info.name = gstrdup(pname);
      info.kind = VAR_LOCAL;
      info.cname = cname;
      info.index = 0;
      info.boxed = boxed;
      env_push(ctx->env, info);
    }
    if (c->guard) {
      char *gtmp = new_temp_name(ctx, "guard");
      gen_printf(ctx, "  RsValue %s = rs_nil();\n", gtmp);
      gen_expr(ctx, c->guard, gtmp);
      gen_printf(ctx, "  if (!rs_truthy(%s)) rs_throw(\"guard failed\");\n", gtmp);
    }
    gen_expr(ctx, c->body, result);
    gen_printf(ctx, "  return %s;\n", result);
    return;
  }
  {
    char **arg_vars = gmalloc(sizeof(char *) * (fn->arity ? fn->arity : 1));
    char done_label[64];
    snprintf(done_label, sizeof(done_label), "rs_done_%d", fn->id);
    for (i = 0; i < fn->arity; i++) {
      arg_vars[i] = new_temp_name(ctx, "arg");
      gen_printf(ctx, "  RsValue %s = args[%d];\n", arg_vars[i], i);
    }
    for (i = 0; i < fn->nclauses; i++) {
      Clause *c = fn->clauses[i];
      int saved_env = ctx->env->len;
      char *okv = new_temp_name(ctx, "ok");
      int j;
      gen_line_directive(ctx, c->line);
      gen_printf(ctx, "  {\n");
      gen_printf(ctx, "  int %s = 1;\n", okv);
      pattern_vars_declare(ctx, c->pats, c->npats);
      for (j = 0; j < c->npats && j < fn->arity; j++)
        gen_pattern_binding(ctx, arg_vars[j], c->pats[j], okv);
      if (c->guard) {
        char *gtmp = new_temp_name(ctx, "guard");
        gen_printf(ctx, "  RsValue %s = rs_nil();\n", gtmp);
        gen_expr(ctx, c->guard, gtmp);
        gen_printf(ctx, "  if (%s) %s = rs_truthy(%s);\n", okv, okv, gtmp);
      }
      gen_printf(ctx, "  if (%s) {\n", okv);
      gen_expr(ctx, c->body, result);
      gen_printf(ctx, "  goto %s;\n", done_label);
      gen_printf(ctx, "  }\n");
      gen_printf(ctx, "  }\n");
      ctx->env->len = saved_env;
    }
    gen_printf(ctx, "  rs_throw(\"non-exhaustive match\");\n");
    gen_printf(ctx, "%s: ;\n", done_label);
    gen_printf(ctx, "  return %s;\n", result);
  }
}

static void generate_one_function(int fn_id) {
  GenFn *fn_ptr = &gen_fns[fn_id];
  GenCtx ctx;
  StrBuf out;
  Env env;
  NameList boxed;
  int temp_counter = 0;
  int loop_depth = 0;
  int is_main = fn_id == -2;
  int i;
  (void)is_main;
  sb_init(&out);
  env_init(&env);
  names_init(&boxed);
  memset(&ctx, 0, sizeof(ctx));
  ctx.out = &out;
  ctx.env = &env;
  ctx.temp_counter = temp_counter;
  ctx.loop_depth = loop_depth;
  ctx.current_fn = fn_id;
  ctx.is_main = strcmp(fn_ptr->name, "<main>") == 0;
  ctx.fn_name = fn_ptr->name;
  for (i = 0; i < fn_ptr->ncaps; i++) {
    VarInfo info;
    info.name = gstrdup(fn_ptr->cap_names[i]);
    info.kind = VAR_CAPTURE;
    info.cname = NULL;
    info.index = i;
    info.boxed = fn_ptr->cap_boxed[i];
    env_push(&env, info);
  }
  compute_boxed_for_clauses(fn_ptr, &boxed);
  ctx.boxed = boxed;
  ctx.unit = fn_ptr->unit;
  gen_line_directive(&ctx, fn_ptr->line);
  sb_printf(&out, "static RsValue rs_fn_%d(RsValue *args, int nargs, RsClosure *closure) {\n  (void)nargs; (void)closure;\n", fn_id);
  generate_function_body(&ctx, fn_ptr);
  sb_puts(&out, "}\n");
  gen_fns[fn_id].body_text = out.data ? out.data : gstrdup("");
  (void)loop_depth;
}

static int gen_closure_with_clauses(GenCtx *ctx, Clause **clauses, int nclauses, const char *name, const char *target, int line) {
  NameList free_vars;
  char **cap_names = NULL;
  int *cap_boxed = NULL;
  int ncaps = 0;
  int arity = nclauses ? clauses[0]->npats : 0;
  int fn_id;
  int i;
  names_init(&free_vars);
  {
    int ci;
    for (ci = 0; ci < nclauses; ci++) collect_free_clause(clauses[ci], &free_vars);
  }
  for (i = 0; i < free_vars.len; i++) {
    VarInfo *info = env_lookup(ctx->env, free_vars.items[i]);
    if (info && (info->kind == VAR_LOCAL || info->kind == VAR_CAPTURE)) {
      cap_names = grealloc(cap_names, sizeof(char *) * (ncaps + 1));
      cap_boxed = grealloc(cap_boxed, sizeof(int) * (ncaps + 1));
      cap_names[ncaps] = gstrdup(free_vars.items[i]);
      cap_boxed[ncaps] = info->boxed;
      ncaps++;
    }
  }
  fn_id = gen_new_fn(name, clauses, nclauses, arity, cap_names, cap_boxed, ncaps);
  gen_fns[fn_id].line = line;
  gen_fns[fn_id].unit = ctx->unit;
  {
    char *arr_name = new_temp_name(ctx, "caps");
    gen_printf(ctx, "RsValue *%s = NULL;\n", arr_name);
    if (ncaps) gen_printf(ctx, "%s = rs_xmalloc(sizeof(RsValue) * %d);\n", arr_name, ncaps);
    for (i = 0; i < ncaps; i++) {
      VarInfo *info = env_lookup(ctx->env, cap_names[i]);
      char *expr = load_expr_for_var(info);
      if (info->kind == VAR_LOCAL && info->boxed)
        gen_printf(ctx, "%s[%d] = rs_cell_value(%s);\n", arr_name, i, info->cname);
      else if (info->kind == VAR_CAPTURE && info->boxed)
        gen_printf(ctx, "%s[%d] = closure->caps[%d];\n", arr_name, i, info->index);
      else
        gen_printf(ctx, "%s[%d] = %s;\n", arr_name, i, expr);
      free(expr);
    }
    gen_printf(ctx, "%s = rs_make_func(%d, %s, %d);\n", target, fn_id, arr_name, ncaps);
  }
  generate_one_function(fn_id);
  return fn_id;
}

static int gen_lambda_value(GenCtx *ctx, Node *lam, const char *target) {
  Clause *c = gmalloc(sizeof(Clause));
  Clause **arr = gmalloc(sizeof(Clause *));
  memset(c, 0, sizeof(*c));
  c->pats = lam->pats;
  c->npats = lam->npats;
  c->body = lam->kids[0];
  c->line = lam->kids[0] ? lam->kids[0]->line : lam->line;
  arr[0] = c;
  return gen_closure_with_clauses(ctx, arr, 1, "<lambda>", target, lam->line);
}

typedef struct {
  char *name;
  Clause **clauses;
  int nclauses;
  int cap;
  int is_func;
  char *cname;
  int boxed;
} GroupedBind;

static GroupedBind *group_binds(Bind **binds, int nbinds, int *out_count) {
  GroupedBind *groups = NULL;
  int ngroups = 0;
  int i, j;
  for (i = 0; i < nbinds; i++) {
    Bind *b = binds[i];
    GroupedBind *g = NULL;
    for (j = 0; j < ngroups; j++) {
      if (strcmp(groups[j].name, b->name) == 0) { g = &groups[j]; break; }
    }
    if (!g) {
      groups = grealloc(groups, sizeof(GroupedBind) * (ngroups + 1));
      g = &groups[ngroups++];
      memset(g, 0, sizeof(*g));
      g->name = gstrdup(b->name);
    }
    {
      int nc = 0;
      Clause **normalized = normalize_function_clauses(b, &nc);
      int k;
      for (k = 0; k < nc; k++) {
        if (g->nclauses >= g->cap) {
          g->cap = g->cap ? g->cap * 2 : 4;
          g->clauses = grealloc(g->clauses, sizeof(Clause *) * g->cap);
        }
        g->clauses[g->nclauses++] = normalized[k];
      }
      if (bind_is_function(b)) g->is_func = 1;
    }
  }
  *out_count = ngroups;
  return groups;
}

static void gen_let_binds(GenCtx *ctx, Bind **binds, int nbinds) {
  int ngroups = 0;
  GroupedBind *groups = group_binds(binds, nbinds, &ngroups);
  int i;
  for (i = 0; i < ngroups; i++) {
    GroupedBind *g = &groups[i];
    g->boxed = g->is_func || names_contains(&ctx->boxed, g->name);
    g->cname = fresh_local_name(ctx, g->name);
    gen_line_directive(ctx, g->nclauses > 0 && g->clauses[0] ? g->clauses[0]->line : 0);
    if (g->boxed) gen_printf(ctx, "RsCell *%s = rs_cell_new(rs_nil());\n", g->cname);
    else gen_printf(ctx, "RsValue %s = rs_nil();\n", g->cname);
    {
      VarInfo info;
      info.name = gstrdup(g->name);
      info.kind = VAR_LOCAL;
      info.cname = g->cname;
      info.index = 0;
      info.boxed = g->boxed;
      env_push(ctx->env, info);
    }
  }
  for (i = 0; i < ngroups; i++) {
    GroupedBind *g = &groups[i];
    gen_line_directive(ctx, g->nclauses > 0 && g->clauses[0] ? g->clauses[0]->line : 0);
    if (g->is_func) {
      char *tmp = new_temp_name(ctx, "fnval");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_closure_with_clauses(ctx, g->clauses, g->nclauses, g->name, tmp, g->nclauses > 0 && g->clauses[0] ? g->clauses[0]->line : 0);
      if (g->boxed) gen_printf(ctx, "%s->value = %s;\n", g->cname, tmp);
      else gen_printf(ctx, "%s = %s;\n", g->cname, tmp);
    } else {
      char *tmp = new_temp_name(ctx, "init");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, g->clauses[0]->body, tmp);
      if (g->boxed) gen_printf(ctx, "%s->value = %s;\n", g->cname, tmp);
      else gen_printf(ctx, "%s = %s;\n", g->cname, tmp);
    }
  }
}

static void gen_expr(GenCtx *ctx, Node *e, const char *target);

static int resolve_store_var(GenCtx *ctx, const char *name, VarInfo *out) {
  VarInfo *local = env_lookup(ctx->env, name);
  int i;
  if (local) { *out = *local; return 1; }
  for (i = 0; i < gen_global_count; i++) {
    if (strcmp(gen_globals[i].name, name) == 0) {
      out->name = gstrdup(name); out->kind = VAR_GLOBAL; out->cname = NULL; out->index = gen_globals[i].index; out->boxed = 0;
      return 1;
    }
  }
  if (name[0] == '$' || ctx->is_main) {
    int idx = ensure_global(name);
    out->name = gstrdup(name); out->kind = VAR_GLOBAL; out->cname = NULL; out->index = idx; out->boxed = 0;
    return 1;
  }
  {
    int boxed = names_contains(&ctx->boxed, name);
    char *cname = fresh_local_name(ctx, name);
    VarInfo info;
    if (boxed) gen_printf(ctx, "RsCell *%s = rs_cell_new(rs_nil());\n", cname);
    else gen_printf(ctx, "RsValue %s = rs_nil();\n", cname);
    info.name = gstrdup(name);
    info.kind = VAR_LOCAL;
    info.cname = cname;
    info.index = 0;
    info.boxed = boxed;
    env_push(ctx->env, info);
    *out = info;
    return 1;
  }
}

static void gen_store_var(GenCtx *ctx, const char *name, const char *value_temp, const char *target) {
  VarInfo info;
  if (!resolve_store_var(ctx, name, &info)) {
    fprintf(stderr, "cannot assign to %s\n", name);
    exit(1);
  }
  gen_assign_to_var(ctx, &info, value_temp);
  {
    char *expr = load_expr_for_var(&info);
    gen_printf(ctx, "%s = %s;\n", target, expr);
    free(expr);
  }
}

static void gen_comprehension(GenCtx *ctx, Node *comp, const char *target);

static void gen_comp_gens(GenCtx *ctx, Node *comp, int idx, const char *acc) {
  Gen *g;
  char *tmp;
  if (idx >= comp->ngens) {
    tmp = new_temp_name(ctx, "elem");
    gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
    gen_expr(ctx, comp->kids[0], tmp);
    gen_printf(ctx, "rs_list_push(%s.list, %s);\n", acc, tmp);
    return;
  }
  g = comp->gens[idx];
  if (g->is_guard) {
    char *gt = new_temp_name(ctx, "guard");
    gen_printf(ctx, "RsValue %s = rs_nil();\n", gt);
    gen_expr(ctx, g->expr, gt);
    gen_printf(ctx, "if (rs_truthy(%s)) {\n", gt);
    gen_comp_gens(ctx, comp, idx + 1, acc);
    gen_printf(ctx, "}\n");
    return;
  }
  {
    char *src = new_temp_name(ctx, "src");
    char *elem = new_temp_name(ctx, "elem");
    char *okv = new_temp_name(ctx, "ok");
    char *idx_name = new_temp_name(ctx, "idx");
    int saved_env = ctx->env->len;
    gen_printf(ctx, "RsValue %s = rs_nil();\n", src);
    gen_expr(ctx, g->expr, src);
    gen_printf(ctx, "for (size_t %s = 0; %s.tag == RS_LIST && %s < %s.list->len; %s++) {\n", idx_name, src, idx_name, src, idx_name);
    gen_printf(ctx, "RsValue %s = %s.list->items[%s];\n", elem, src, idx_name);
    gen_printf(ctx, "int %s = 1;\n", okv);
    {
      Pattern *one[1];
      one[0] = g->pat;
      pattern_vars_declare(ctx, one, 1);
    }
    gen_pattern_binding(ctx, elem, g->pat, okv);
    gen_printf(ctx, "if (!%s) continue;\n", okv);
    gen_comp_gens(ctx, comp, idx + 1, acc);
    gen_printf(ctx, "}\n");
    ctx->env->len = saved_env;
  }
}

static void gen_comprehension(GenCtx *ctx, Node *comp, const char *target) {
  char *acc = new_temp_name(ctx, "acc");
  gen_printf(ctx, "RsList *%s_list = rs_list_new();\n", acc);
  gen_printf(ctx, "RsValue %s = rs_list_val(%s_list);\n", acc, acc);
  gen_comp_gens(ctx, comp, 0, acc);
  gen_printf(ctx, "%s = %s;\n", target, acc);
}

static void gen_case(GenCtx *ctx, Node *e, const char *target) {
  char *scrut = new_temp_name(ctx, "scrut");
  char *matched = new_temp_name(ctx, "matched");
  int i;
  gen_printf(ctx, "RsValue %s = rs_nil();\n", scrut);
  gen_expr(ctx, e->kids[0], scrut);
  gen_printf(ctx, "int %s = 0;\n", matched);
  for (i = 0; i < e->nalts; i++) {
    Clause *alt = e->alts[i];
    int saved_env = ctx->env->len;
    char *okv = new_temp_name(ctx, "ok");
    gen_line_directive(ctx, alt->line);
    gen_printf(ctx, "{\n");
    gen_printf(ctx, "int %s = 1;\n", okv);
    pattern_vars_declare(ctx, alt->pats, alt->npats);
    gen_pattern_binding(ctx, scrut, alt->pats[0], okv);
    if (alt->guard) {
      char *gtmp = new_temp_name(ctx, "guard");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", gtmp);
      gen_expr(ctx, alt->guard, gtmp);
      gen_printf(ctx, "if (%s) %s = rs_truthy(%s);\n", okv, okv, gtmp);
    }
    gen_printf(ctx, "if (%s && !%s) { %s = 1;\n", okv, matched, matched);
    gen_expr(ctx, alt->body, target);
    gen_printf(ctx, "}\n");
    gen_printf(ctx, "}\n");
    ctx->env->len = saved_env;
  }
}

static const char *builtin_ho_partial_names[] = {
  "map", "filter", "select", "reject", "reduce", "foldl", "each", "sort_by",
  "group_by", "flat_map", "partition", "zip_with", "any", "all", "min_by",
  "max_by", "each_with_index", NULL
};

static int is_ho_partial_builtin(const char *name) {
  int i;
  for (i = 0; builtin_ho_partial_names[i]; i++) if (strcmp(builtin_ho_partial_names[i], name) == 0) return 1;
  return 0;
}

static int node_is_int_lit(Node *e, int64_t *out) {
  if (e && e->kind == EX_INT) { *out = e->ival; return 1; }
  return 0;
}

static void gen_emit_int_lit(GenCtx *ctx, const char *target, int64_t v) {
  if (v == INT64_MIN) {
    gen_printf(ctx, "%s = rs_int((int64_t)0x8000000000000000ULL);\n", target);
    return;
  }
  gen_printf(ctx, "%s = rs_int((int64_t)%lldLL);\n", target, (long long)v);
}

static int gen_fold_int_arith(GenCtx *ctx, Node *e, const char *target) {
  const char *op = e->text ? e->text : "";
  int64_t x, y;
  if (e->nkids < 2) return 0;
  if (!node_is_int_lit(e->kids[0], &x) || !node_is_int_lit(e->kids[1], &y)) return 0;
  if (strcmp(op, "+") == 0) { gen_emit_int_lit(ctx, target, (int64_t)((uint64_t)x + (uint64_t)y)); return 1; }
  if (strcmp(op, "-") == 0) { gen_emit_int_lit(ctx, target, (int64_t)((uint64_t)x - (uint64_t)y)); return 1; }
  if (strcmp(op, "*") == 0) { gen_emit_int_lit(ctx, target, (int64_t)((uint64_t)x * (uint64_t)y)); return 1; }
  if (y == 0) return 0;
  if (x == INT64_MIN && y == -1) return 0;
  if (strcmp(op, "/") == 0) {
    int64_t q = x / y;
    int64_t r = x % y;
    if (r != 0 && ((r < 0) != (y < 0))) q -= 1;
    gen_emit_int_lit(ctx, target, q);
    return 1;
  }
  if (strcmp(op, "%") == 0) {
    int64_t r = x % y;
    if (r != 0 && ((r < 0) != (y < 0))) r += y;
    gen_emit_int_lit(ctx, target, r);
    return 1;
  }
  if (strcmp(op, "**") == 0) {
    uint64_t result = 1;
    uint64_t base = (uint64_t)x;
    int64_t ev = y;
    if (ev < 0) return 0;
    while (ev > 0) {
      if (ev & 1) result *= base;
      base *= base;
      ev >>= 1;
    }
    gen_emit_int_lit(ctx, target, (int64_t)result);
    return 1;
  }
  return 0;
}

static int gen_fold_str_concat(GenCtx *ctx, Node *e, const char *target) {
  const char *op = e->text ? e->text : "";
  StrBuf joined;
  if (e->nkids < 2) return 0;
  if (strcmp(op, "+") != 0 && strcmp(op, "++") != 0) return 0;
  if (e->kids[0]->kind != EX_STR || e->kids[1]->kind != EX_STR) return 0;
  sb_init(&joined);
  sb_puts(&joined, e->kids[0]->text ? e->kids[0]->text : "");
  sb_puts(&joined, e->kids[1]->text ? e->kids[1]->text : "");
  gen_printf(ctx, "%s = rs_str(", target);
  gen_c_string_literal(ctx->out, joined.data ? joined.data : "");
  gen_printf(ctx, ");\n");
  free(joined.data);
  return 1;
}

typedef struct {
  int kind;
  int64_t i;
  double f;
  int b;
  const char *s;
  size_t slen;
} LitScalar;

static int node_lit_scalar(Node *e, LitScalar *out) {
  if (!e) return 0;
  switch (e->kind) {
    case EX_INT: out->kind = 0; out->i = e->ival; return 1;
    case EX_FLOAT: out->kind = 1; out->f = e->fval; return 1;
    case EX_BOOL: out->kind = 2; out->b = e->bval; return 1;
    case EX_NIL: out->kind = 3; return 1;
    case EX_STR: out->kind = 4; out->s = e->text ? e->text : ""; out->slen = strlen(out->s); return 1;
    case EX_SYM: out->kind = 5; out->s = e->text ? e->text : ""; out->slen = strlen(out->s); return 1;
    default: return 0;
  }
}

static const char *lit_type_name(const LitScalar *l) {
  switch (l->kind) {
    case 0: return "Int";
    case 1: return "Float";
    case 2: return "Bool";
    case 3: return "Nil";
    case 4: return "String";
    default: return "Symbol";
  }
}

static int lit_is_num(const LitScalar *l) { return l->kind == 0 || l->kind == 1; }
static int lit_is_str(const LitScalar *l) { return l->kind == 4 || l->kind == 5; }

static double lit_as_double(const LitScalar *l) {
  return l->kind == 0 ? (double)l->i : l->f;
}

static int lit_equal(const LitScalar *a, const LitScalar *b) {
  if (lit_is_num(a) && lit_is_num(b)) return lit_as_double(a) == lit_as_double(b);
  if (lit_is_str(a) && lit_is_str(b))
    return a->slen == b->slen && memcmp(a->s, b->s, a->slen) == 0;
  if (a->kind != b->kind) return 0;
  if (a->kind == 2) return a->b == b->b;
  if (a->kind == 3) return 1;
  return 0;
}

static int lit_compare(const LitScalar *a, const LitScalar *b) {
  int c;
  if (lit_is_num(a) && lit_is_num(b)) {
    double x = lit_as_double(a), y = lit_as_double(b);
    return x < y ? -1 : (x > y ? 1 : 0);
  }
  if (lit_is_str(a) && lit_is_str(b)) {
    size_t n = a->slen < b->slen ? a->slen : b->slen;
    c = memcmp(a->s, b->s, n);
    if (c) return c < 0 ? -1 : 1;
    return a->slen < b->slen ? -1 : (a->slen > b->slen ? 1 : 0);
  }
  if (a->kind == 2 && b->kind == 2) return a->b < b->b ? -1 : (a->b > b->b ? 1 : 0);
  c = strcmp(lit_type_name(a), lit_type_name(b));
  return c < 0 ? -1 : (c > 0 ? 1 : 0);
}

static int gen_fold_compare(GenCtx *ctx, Node *e, const char *target) {
  const char *op = e->text ? e->text : "";
  LitScalar a, b;
  int eq;
  int cmp;
  if (e->nkids < 2) return 0;
  if (!node_lit_scalar(e->kids[0], &a) || !node_lit_scalar(e->kids[1], &b)) return 0;
  if (strcmp(op, "==") == 0) {
    eq = lit_equal(&a, &b);
    gen_printf(ctx, "%s = rs_bool(%d);\n", target, eq);
    return 1;
  }
  if (strcmp(op, "!=") == 0) {
    eq = lit_equal(&a, &b);
    gen_printf(ctx, "%s = rs_bool(%d);\n", target, !eq);
    return 1;
  }
  cmp = lit_compare(&a, &b);
  if (strcmp(op, "<") == 0) { gen_printf(ctx, "%s = rs_bool(%d);\n", target, cmp < 0); return 1; }
  if (strcmp(op, ">") == 0) { gen_printf(ctx, "%s = rs_bool(%d);\n", target, cmp > 0); return 1; }
  if (strcmp(op, "<=") == 0) { gen_printf(ctx, "%s = rs_bool(%d);\n", target, cmp <= 0); return 1; }
  if (strcmp(op, ">=") == 0) { gen_printf(ctx, "%s = rs_bool(%d);\n", target, cmp >= 0); return 1; }
  return 0;
}

static int gen_fold_builtin_call(GenCtx *ctx, const char *name, int nargs, Node **args, const char *target) {
  if (nargs != 1) return 0;
  {
    Node *a = args[0];
    if (!a) return 0;
    if (strcmp(name, "type_of") == 0 || strcmp(name, "type") == 0 || strcmp(name, "class_of") == 0) {
      const char *tn = NULL;
      if (a->kind == EX_INT) tn = "Int";
      else if (a->kind == EX_FLOAT) tn = "Float";
      else if (a->kind == EX_BOOL) tn = "Bool";
      else if (a->kind == EX_STR) tn = "String";
      else if (a->kind == EX_SYM) tn = "Symbol";
      else if (a->kind == EX_NIL) tn = "Nil";
      if (!tn) return 0;
      gen_printf(ctx, "%s = rs_str(\"%s\");\n", target, tn);
      return 1;
    }
    if (strcmp(name, "is_nil") == 0) {
      if (a->kind == EX_NIL) { gen_printf(ctx, "%s = rs_bool(1);\n", target); return 1; }
      if (a->kind == EX_INT || a->kind == EX_FLOAT || a->kind == EX_BOOL ||
          a->kind == EX_STR || a->kind == EX_SYM) {
        gen_printf(ctx, "%s = rs_bool(0);\n", target);
        return 1;
      }
      return 0;
    }
    if (strcmp(name, "length") == 0 || strcmp(name, "len") == 0) {
      if (a->kind != EX_STR) return 0;
      gen_printf(ctx, "%s = rs_int((int64_t)%zu);\n", target, strlen(a->text ? a->text : ""));
      return 1;
    }
    if (strcmp(name, "abs") == 0) {
      int64_t v;
      if (a->kind != EX_INT) return 0;
      v = a->ival;
      gen_emit_int_lit(ctx, target, v < 0 ? (int64_t)(0ULL - (uint64_t)v) : v);
      return 1;
    }
    if (strcmp(name, "int_sign") == 0) {
      int64_t v;
      if (a->kind != EX_INT) return 0;
      v = a->ival;
      gen_emit_int_lit(ctx, target, v > 0 ? 1 : (v < 0 ? -1 : 0));
      return 1;
    }
    if (strcmp(name, "str_reverse") == 0) {
      const char *s;
      size_t n;
      size_t i;
      StrBuf rev;
      if (a->kind != EX_STR) return 0;
      s = a->text ? a->text : "";
      n = strlen(s);
      sb_init(&rev);
      for (i = n; i > 0; i--) sb_putc(&rev, s[i - 1]);
      gen_printf(ctx, "%s = rs_str(", target);
      gen_c_string_literal(ctx->out, rev.data ? rev.data : "");
      gen_printf(ctx, ");\n");
      free(rev.data);
      return 1;
    }
  }
  return 0;
}

static int gen_fold_list_concat(GenCtx *ctx, Node *e, const char *target) {
  const char *op = e->text ? e->text : "";
  char *lname;
  int i;
  if (e->nkids < 2) return 0;
  if (strcmp(op, "++") != 0) return 0;
  if (e->kids[0]->kind != EX_LIST || e->kids[1]->kind != EX_LIST) return 0;
  lname = new_temp_name(ctx, "listp");
  gen_printf(ctx, "RsList *%s = rs_list_new();\n", lname);
  for (i = 0; i < 2; i++) {
    Node *src = e->kids[i];
    int j;
    for (j = 0; j < src->nkids; j++) {
      char *tmp = new_temp_name(ctx, "item");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, src->kids[j], tmp);
      gen_printf(ctx, "rs_list_push(%s, %s);\n", lname, tmp);
    }
  }
  gen_printf(ctx, "%s = rs_list_val(%s);\n", target, lname);
  return 1;
}

static void gen_call(GenCtx *ctx, Node *call, const char *target) {
  int nargs = call->nkids - 1;
  char *callee = new_temp_name(ctx, "callee");
  char **arg_temps = gmalloc(sizeof(char *) * (nargs > 0 ? nargs : 1));
  char *args_expr;
  StrBuf arr;
  int i;
  if (call->nkids > 0 && call->kids[0]->kind == EX_VAR) {
    VarInfo binfo;
    if (resolve_var(ctx, call->kids[0]->text, &binfo) && binfo.kind == VAR_BUILTIN &&
        !(is_ho_partial_builtin(binfo.name) && nargs == 1)) {
      if (gen_fold_builtin_call(ctx, binfo.name, nargs, call->kids + 1, target)) {
        free(arg_temps);
        return;
      }
      for (i = 0; i < nargs; i++) {
        arg_temps[i] = new_temp_name(ctx, "arg");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", arg_temps[i]);
        gen_expr(ctx, call->kids[i + 1], arg_temps[i]);
      }
      sb_init(&arr);
      if (nargs == 0) sb_puts(&arr, "NULL");
      else {
        sb_printf(&arr, "(RsValue[]){");
        for (i = 0; i < nargs; i++) {
          if (i) sb_puts(&arr, ", ");
          sb_puts(&arr, arg_temps[i]);
        }
        sb_puts(&arr, "}");
      }
      args_expr = arr.data ? arr.data : gstrdup("NULL");
      gen_printf(ctx, "%s = rs_builtin_by_name(\"%s\", %d, %s);\n", target, binfo.name, nargs, args_expr);
      free(args_expr);
      free(arg_temps);
      return;
    }
  }
  gen_printf(ctx, "RsValue %s = rs_nil();\n", callee);
  gen_expr(ctx, call->kids[0], callee);
  for (i = 0; i < nargs; i++) {
    arg_temps[i] = new_temp_name(ctx, "arg");
    gen_printf(ctx, "RsValue %s = rs_nil();\n", arg_temps[i]);
    gen_expr(ctx, call->kids[i + 1], arg_temps[i]);
  }
  sb_init(&arr);
  if (nargs == 0) sb_puts(&arr, "NULL");
  else {
    sb_printf(&arr, "(RsValue[]){");
    for (i = 0; i < nargs; i++) {
      if (i) sb_puts(&arr, ", ");
      sb_puts(&arr, arg_temps[i]);
    }
    sb_puts(&arr, "}");
  }
  args_expr = arr.data ? arr.data : gstrdup("NULL");
  gen_printf(ctx, "%s = rs_call(%s, %d, %s);\n", target, callee, nargs, args_expr);
  free(args_expr);
  free(arg_temps);
}

static void gen_method_call(GenCtx *ctx, Node *node, const char *target) {
  int nargs = node->nkids - 1;
  char *recv = new_temp_name(ctx, "recv");
  char **arg_temps = gmalloc(sizeof(char *) * (nargs > 0 ? nargs : 1));
  StrBuf arr;
  char *args_expr;
  int i;
  gen_printf(ctx, "RsValue %s = rs_nil();\n", recv);
  gen_expr(ctx, node->kids[0], recv);
  for (i = 0; i < nargs; i++) {
    arg_temps[i] = new_temp_name(ctx, "marg");
    gen_printf(ctx, "RsValue %s = rs_nil();\n", arg_temps[i]);
    gen_expr(ctx, node->kids[i + 1], arg_temps[i]);
  }
  sb_init(&arr);
  if (nargs == 0) sb_puts(&arr, "NULL");
  else {
    sb_printf(&arr, "(RsValue[]){");
    for (i = 0; i < nargs; i++) {
      if (i) sb_puts(&arr, ", ");
      sb_puts(&arr, arg_temps[i]);
    }
    sb_puts(&arr, "}");
  }
  args_expr = arr.data ? arr.data : gstrdup("NULL");
  gen_printf(ctx, "%s = rs_method(%s, \"%s\", %d, %s);\n", target, recv, node->text, nargs, args_expr);
  free(args_expr);
  free(arg_temps);
}

static void gen_builtin2(GenCtx *ctx, const char *fname, const char *a, const char *b, const char *target) {
  gen_printf(ctx, "%s = rs_builtin_by_name(\"%s\", 2, (RsValue[]){%s, %s});\n", target, fname, a, b);
}

static Pattern *pat_new_local(PatternKind kind) {
  Pattern *pat = gmalloc(sizeof(Pattern));
  memset(pat, 0, sizeof(*pat));
  pat->kind = kind;
  return pat;
}

static void gen_expr(GenCtx *ctx, Node *e, const char *target) {
  int i;
  if (!e) { gen_printf(ctx, "%s = rs_nil();\n", target); return; }
  switch (e->kind) {
    case EX_EMPTY: case EX_NIL:
      gen_printf(ctx, "%s = rs_nil();\n", target); return;
    case EX_INT: gen_emit_int_lit(ctx, target, e->ival); return;
    case EX_FLOAT: gen_printf(ctx, "%s = rs_float(strtod(\"%.17g\", NULL));\n", target, e->fval); return;
    case EX_BOOL: gen_printf(ctx, "%s = rs_bool(%d);\n", target, e->bval); return;
    case EX_STR: {
      gen_printf(ctx, "%s = rs_str(", target);
      {
        StrBuf one;
        sb_init(&one);
        gen_c_string_literal(&one, e->text ? e->text : "");
        sb_puts(ctx->out, one.data);
        free(one.data);
      }
      gen_printf(ctx, ");\n");
      return;
    }
    case EX_SYM: gen_printf(ctx, "%s = rs_sym(\"%s\");\n", target, e->text); return;
    case EX_VAR: gen_load_var(ctx, e->text, target); return;
    case EX_GLOBAL: {
      VarInfo info;
      if (resolve_var(ctx, e->text, &info)) {
        char *expr = load_expr_for_var(&info);
        gen_printf(ctx, "%s = %s;\n", target, expr);
        free(expr);
      } else {
        int idx = ensure_global(e->text);
        gen_printf(ctx, "%s = rs_globals[%d];\n", target, idx);
      }
      return;
    }
    case EX_LIST: {
      char *lname = new_temp_name(ctx, "listp");
      gen_printf(ctx, "RsList *%s = rs_list_new();\n", lname);
      for (i = 0; i < e->nkids; i++) {
        char *tmp = new_temp_name(ctx, "item");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
        gen_expr(ctx, e->kids[i], tmp);
        gen_printf(ctx, "rs_list_push(%s, %s);\n", lname, tmp);
      }
      gen_printf(ctx, "%s = rs_list_val(%s);\n", target, lname);
      return;
    }
    case EX_DICT: {
      char *dname = new_temp_name(ctx, "dictp");
      gen_printf(ctx, "RsDict *%s = rs_dict_new();\n", dname);
      for (i = 0; i + 1 < e->nkids; i += 2) {
        char *kt = new_temp_name(ctx, "key");
        char *vt = new_temp_name(ctx, "val");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", kt);
        gen_printf(ctx, "RsValue %s = rs_nil();\n", vt);
        gen_expr(ctx, e->kids[i], kt);
        gen_expr(ctx, e->kids[i + 1], vt);
        gen_printf(ctx, "rs_dict_set(%s, %s, %s);\n", dname, kt, vt);
      }
      gen_printf(ctx, "%s = rs_dict_val(%s);\n", target, dname);
      return;
    }
    case EX_INTERP: {
      int part_idx = 0;
      gen_printf(ctx, "%s = rs_str(\"\");\n", target);
      for (i = 0; i < e->nparts; i++) {
        if (!e->parts[i].interp) {
          char *tmp = new_temp_name(ctx, "part");
          gen_printf(ctx, "RsValue %s = rs_str(", tmp);
          {
            StrBuf one;
            sb_init(&one);
            gen_c_string_literal(&one, e->parts[i].text);
            sb_puts(ctx->out, one.data);
            free(one.data);
          }
          gen_printf(ctx, ");\n%s = rs_add(%s, %s);\n", target, target, tmp);
        } else {
          char *tmp = new_temp_name(ctx, "part");
          gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
          gen_expr(ctx, e->kids[part_idx++], tmp);
          gen_printf(ctx, "%s = rs_add(%s, rs_string_of(%s));\n", target, target, tmp);
        }
      }
      return;
    }
    case EX_RANGE: {
      char *lo = new_temp_name(ctx, "lo");
      char *hi = new_temp_name(ctx, "hi");
      gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lo, hi);
      gen_expr(ctx, e->kids[0], lo);
      gen_expr(ctx, e->kids[1], hi);
      gen_printf(ctx, "%s = rs_range(%d, %s, %s);\n", target, e->flag, lo, hi);
      return;
    }
    case EX_LAMBDA: (void)gen_lambda_value(ctx, e, target); return;
    case EX_CALL: gen_call(ctx, e, target); return;
    case EX_METHOD: gen_method_call(ctx, e, target); return;
    case EX_FIELD: {
      char *recv = new_temp_name(ctx, "recv");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", recv);
      gen_expr(ctx, e->kids[0], recv);
      gen_printf(ctx, "%s = rs_method(%s, \"%s\", 0, NULL);\n", target, recv, e->text);
      return;
    }
    case EX_INDEX: {
      char *cont = new_temp_name(ctx, "cont");
      char *idx = new_temp_name(ctx, "idx");
      gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", cont, idx);
      gen_expr(ctx, e->kids[0], cont);
      gen_expr(ctx, e->kids[1], idx);
      gen_printf(ctx, "%s = rs_index(%s, %s);\n", target, cont, idx);
      return;
    }
    case EX_STOREINDEX: {
      char *cont = new_temp_name(ctx, "cont");
      char *idx = new_temp_name(ctx, "idx");
      char *val = new_temp_name(ctx, "val");
      gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", cont, idx, val);
      gen_expr(ctx, e->kids[0], cont);
      gen_expr(ctx, e->kids[1], idx);
      gen_expr(ctx, e->kids[2], val);
      gen_printf(ctx, "%s = rs_store_index(%s, %s, %s);\n", target, cont, idx, val);
      return;
    }
    case EX_IF: {
      char *cond = new_temp_name(ctx, "cond");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", cond);
      gen_expr(ctx, e->kids[0], cond);
      gen_printf(ctx, "if (rs_truthy(%s)) {\n", cond);
      gen_line_directive(ctx, e->kids[1] ? e->kids[1]->line : e->line);
      gen_expr(ctx, e->kids[1], target);
      gen_printf(ctx, "} else {\n");
      gen_line_directive(ctx, e->kids[2] ? e->kids[2]->line : e->line);
      gen_expr(ctx, e->kids[2], target);
      gen_printf(ctx, "}\n");
      return;
    }
    case EX_CASE: gen_case(ctx, e, target); return;
    case EX_LET: case EX_LETREC: {
      int saved = ctx->env->len;
      gen_let_binds(ctx, e->binds, e->nbinds);
      gen_expr(ctx, e->kids[0], target);
      ctx->env->len = saved;
      return;
    }
    case EX_SEQ:
      gen_stmt_seq(ctx, e->kids, e->nkids, target);
      return;
    case EX_BINDSTMT:
      gen_let_binds(ctx, e->binds, e->nbinds);
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    case EX_ASSIGN:
      {
        char *tmp = new_temp_name(ctx, "rhs");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
        gen_expr(ctx, e->kids[0], tmp);
        gen_store_var(ctx, e->text, tmp, target);
      }
      return;
    case EX_SET:
      {
        char *tmp = new_temp_name(ctx, "rhs");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
        gen_expr(ctx, e->kids[0], tmp);
        gen_store_var(ctx, e->text, tmp, target);
      }
      return;
    case EX_GLOBALASSIGN: {
      char *tmp = new_temp_name(ctx, "rhs");
      int idx = ensure_global(e->text);
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "rs_globals[%d] = %s;\n%s = %s;\n", idx, tmp, target, tmp);
      return;
    }
    case EX_OPASSIGN: {
      VarInfo info;
      char *cur = new_temp_name(ctx, "cur");
      char *rhs = new_temp_name(ctx, "rhs");
      if (!resolve_store_var(ctx, e->text, &info)) {
        fprintf(stderr, "cannot assign to %s\n", e->text);
        exit(1);
      }
      {
        char *expr = load_expr_for_var(&info);
        gen_printf(ctx, "RsValue %s = %s;\n", cur, expr);
        free(expr);
      }
      gen_printf(ctx, "RsValue %s = rs_nil();\n", rhs);
      gen_expr(ctx, e->kids[0], rhs);
      gen_builtin2(ctx, e->text2, cur, rhs, target);
      gen_assign_to_var(ctx, &info, target);
      return;
    }
    case EX_COMP: gen_comprehension(ctx, e, target); return;
    case EX_WHILE: {
      char *cond = new_temp_name(ctx, "cond");
      gen_printf(ctx, "while (1) {\n");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", cond);
      gen_expr(ctx, e->kids[0], cond);
      gen_printf(ctx, "if (!rs_truthy(%s)) break;\n", cond);
      {
        char *body_tmp = new_temp_name(ctx, "body");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", body_tmp);
        gen_line_directive(ctx, e->kids[1] ? e->kids[1]->line : e->line);
        ctx->loop_depth++;
        gen_expr(ctx, e->kids[1], body_tmp);
        ctx->loop_depth--;
      }
      gen_printf(ctx, "}\n");
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    }
    case EX_FOR: {
      char *src = new_temp_name(ctx, "src");
      char *idx_name = new_temp_name(ctx, "idx");
      char *elem = new_temp_name(ctx, "elem");
      char *okv = new_temp_name(ctx, "ok");
      int saved_env = ctx->env->len;
      gen_printf(ctx, "RsValue %s = rs_nil();\n", src);
      gen_expr(ctx, e->kids[0], src);
      gen_printf(ctx, "for (size_t %s = 0; %s.tag == RS_LIST && %s < %s.list->len; %s++) {\n", idx_name, src, idx_name, src, idx_name);
      gen_printf(ctx, "RsValue %s = %s.list->items[%s];\n", elem, src, idx_name);
      gen_printf(ctx, "int %s = 1;\n", okv);
      pattern_vars_declare(ctx, e->pats, e->npats);
      gen_pattern_binding(ctx, elem, e->pats[0], okv);
      gen_printf(ctx, "if (!%s) continue;\n", okv);
      {
        char *body_tmp = new_temp_name(ctx, "body");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", body_tmp);
        gen_line_directive(ctx, e->kids[1] ? e->kids[1]->line : e->line);
        ctx->loop_depth++;
        gen_expr(ctx, e->kids[1], body_tmp);
        ctx->loop_depth--;
      }
      gen_printf(ctx, "}\n");
      ctx->env->len = saved_env;
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    }
    case EX_RETURN: {
      char *tmp = new_temp_name(ctx, "ret");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "return %s;\n", tmp);
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    }
    case EX_NEG: {
      char *tmp = new_temp_name(ctx, "neg");
      if (e->kids[0] && e->kids[0]->kind == EX_INT) {
        int64_t v = e->kids[0]->ival;
        gen_emit_int_lit(ctx, target, (int64_t)(0ULL - (uint64_t)v));
        return;
      }
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "%s = rs_builtin_by_name(\"-\", 1, (RsValue[]){%s});\n", target, tmp);
      return;
    }
    case EX_NOT: {
      char *tmp = new_temp_name(ctx, "notv");
      if (e->kids[0] && e->kids[0]->kind == EX_BOOL) {
        gen_printf(ctx, "%s = rs_bool(%d);\n", target, !e->kids[0]->bval);
        return;
      }
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "%s = rs_bool(!rs_truthy(%s));\n", target, tmp);
      return;
    }
    case EX_AND: {
      char *lt = new_temp_name(ctx, "lhs");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", lt);
      gen_expr(ctx, e->kids[0], lt);
      gen_printf(ctx, "if (rs_truthy(%s)) {\n", lt);
      gen_expr(ctx, e->kids[1], target);
      gen_printf(ctx, "} else { %s = %s; }\n", target, lt);
      return;
    }
    case EX_OR: {
      char *lt = new_temp_name(ctx, "lhs");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", lt);
      gen_expr(ctx, e->kids[0], lt);
      gen_printf(ctx, "if (rs_truthy(%s)) { %s = %s; } else {\n", lt, target, lt);
      gen_expr(ctx, e->kids[1], target);
      gen_printf(ctx, "}\n");
      return;
    }
    case EX_VARDECL: case EX_VARMUT: {
      int boxed = names_contains(&ctx->boxed, e->text);
      char *cname = gen_declare_local(ctx, e->text, boxed);
      char *tmp = new_temp_name(ctx, "decl");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      if (boxed) gen_printf(ctx, "%s->value = %s;\n%s = %s;\n", cname, tmp, target, tmp);
      else gen_printf(ctx, "%s = %s;\n%s = %s;\n", cname, tmp, target, tmp);
      return;
    }
    case EX_REF: {
      char *tmp = new_temp_name(ctx, "refv");
      char *cellp = new_temp_name(ctx, "cellp");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "RsCell *%s = rs_cell_new(%s);\n%s = rs_cell_value(%s);\n", cellp, tmp, target, cellp);
      return;
    }
    case EX_DEREF: {
      char *tmp = new_temp_name(ctx, "deref");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "%s = rs_deref(%s);\n", target, tmp);
      return;
    }
    case EX_RAW: {
      char **arg_temps = gmalloc(sizeof(char *) * (e->nkids ? e->nkids : 1));
      StrBuf arr;
      char *arr_expr;
      int ai;
      for (ai = 0; ai < e->nkids; ai++) {
        arg_temps[ai] = new_temp_name(ctx, "rawarg");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", arg_temps[ai]);
        gen_expr(ctx, e->kids[ai], arg_temps[ai]);
      }
      sb_init(&arr);
      if (e->nkids == 0) sb_puts(&arr, "NULL");
      else {
        sb_puts(&arr, "(RsValue[]){");
        for (ai = 0; ai < e->nkids; ai++) { if (ai) sb_puts(&arr, ", "); sb_puts(&arr, arg_temps[ai]); }
        sb_puts(&arr, "}");
      }
      arr_expr = arr.data ? arr.data : gstrdup("NULL");
      gen_printf(ctx, "%s = rs_builtin_by_name(\"%s\", %d, %s);\n", target, e->text, e->nkids, arr_expr);
      free(arr_expr);
      free(arg_temps);
      return;
    }
    case EX_RAWBLOCK:
      gen_stmt_seq(ctx, e->kids, e->nkids, target);
      return;
    case EX_TYPEAS: case EX_WITH:
      gen_expr(ctx, e->kids[0], target);
      return;
    case EX_TRY: {
      char *body_tmp = new_temp_name(ctx, "trybody");
      char *handler_tmp = new_temp_name(ctx, "tryhandler");
      Clause *bc = gmalloc(sizeof(Clause));
      Clause **barr = gmalloc(sizeof(Clause *));
      Clause *hc = gmalloc(sizeof(Clause));
      Clause **harr = gmalloc(sizeof(Clause *));
      Pattern *hp = pat_new_local(PAT_VAR);
      memset(bc, 0, sizeof(*bc));
      memset(hc, 0, sizeof(*hc));
      hp->name = gstrdup(e->text);
      bc->body = e->kids[0];
      bc->line = e->kids[0] ? e->kids[0]->line : e->line;
      barr[0] = bc;
      hc->pats = gmalloc(sizeof(Pattern *));
      hc->pats[0] = hp;
      hc->npats = 1;
      hc->body = e->kids[1];
      hc->line = e->kids[1] ? e->kids[1]->line : e->line;
      harr[0] = hc;
      gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", body_tmp, handler_tmp);
      gen_closure_with_clauses(ctx, barr, 1, "<try>", body_tmp, bc->line);
      gen_closure_with_clauses(ctx, harr, 1, "<catch>", handler_tmp, hc->line);
      gen_printf(ctx, "%s = rs_try_impl(%s, %s);\n", target, body_tmp, handler_tmp);
      return;
    }
    case EX_THROW: {
      char *tmp = new_temp_name(ctx, "throwv");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "rs_throw_value(%s);\n", tmp);
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    }
    case EX_UPDATE: {
      char *base = new_temp_name(ctx, "basev");
      char *dictp = new_temp_name(ctx, "dictp");
      char *val = new_temp_name(ctx, "updval");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", base);
      gen_expr(ctx, e->kids[0], base);
      gen_printf(ctx, "RsDict *%s = NULL;\n", dictp);
      gen_printf(ctx, "if (%s.tag != RS_DICT) rs_throw(\"record update expects a dict\");\n", base);
      gen_printf(ctx, "%s = rs_dict_new();\n", dictp);
      gen_printf(ctx, "{ size_t ui; for (ui = 0; ui < %s.dict->len; ui++) rs_dict_set(%s, %s.dict->items[ui].key, %s.dict->items[ui].val); }\n", base, dictp, base, base);
      gen_printf(ctx, "RsValue %s = rs_nil();\n", val);
      gen_expr(ctx, e->kids[1], val);
      gen_printf(ctx, "rs_dict_set(%s, rs_sym(\"%s\"), %s);\n%s = rs_dict_val(%s);\n", dictp, e->text, val, target, dictp);
      return;
    }
    case EX_LAZY: {
      Clause *c = gmalloc(sizeof(Clause));
      Clause **arr = gmalloc(sizeof(Clause *));
      memset(c, 0, sizeof(*c));
      c->body = e->kids[0];
      c->line = e->kids[0] ? e->kids[0]->line : e->line;
      arr[0] = c;
      (void)gen_closure_with_clauses(ctx, arr, 1, "<lazy>", target, e->line);
      return;
    }
    case EX_FORCE: {
      char *tmp = new_temp_name(ctx, "forcev");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      gen_printf(ctx, "%s = rs_call(%s, 0, NULL);\n", target, tmp);
      return;
    }
    case EX_BREAK:
      if (ctx->loop_depth <= 0) { fprintf(stderr, "break outside of a loop\n"); exit(1); }
      gen_printf(ctx, "break;\n");
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    case EX_NEXT:
      if (ctx->loop_depth <= 0) { fprintf(stderr, "next outside of a loop\n"); exit(1); }
      gen_printf(ctx, "continue;\n");
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
    default:
      if (e->kind == EX_INFIX) {
        char *lt = new_temp_name(ctx, "lhs");
        char *rt = new_temp_name(ctx, "rhs");
        const char *op = e->text ? e->text : "+";
        if (gen_fold_int_arith(ctx, e, target)) return;
        if (gen_fold_str_concat(ctx, e, target)) return;
        if (gen_fold_compare(ctx, e, target)) return;
        if (gen_fold_list_concat(ctx, e, target)) return;
        if (strcmp(op, "?:") == 0) {
          gen_printf(ctx, "RsValue %s = rs_nil();\n", lt);
          gen_expr(ctx, e->kids[0], lt);
          gen_printf(ctx, "if (%s.tag == RS_NIL) {\n", lt);
          gen_expr(ctx, e->kids[1], target);
          gen_printf(ctx, "} else { %s = %s; }\n", target, lt);
          return;
        }
        if (strcmp(op, "|>") == 0 || strcmp(op, "|") == 0) {
          Node *rhs = e->kids[1];
          if (rhs->kind == EX_CALL) {
            char *lhs_tmp = new_temp_name(ctx, "pipe");
            char *callee = new_temp_name(ctx, "callee");
            int nargs = rhs->nkids;
            char **arg_temps = gmalloc(sizeof(char *) * (nargs ? nargs : 1));
            StrBuf arr;
            char *arr_expr;
            int ai;
            gen_printf(ctx, "RsValue %s = rs_nil();\n", lhs_tmp);
            gen_expr(ctx, e->kids[0], lhs_tmp);
            gen_printf(ctx, "RsValue %s = rs_nil();\n", callee);
            gen_expr(ctx, rhs->kids[0], callee);
            for (ai = 0; ai < nargs - 1; ai++) {
              arg_temps[ai] = new_temp_name(ctx, "parg");
              gen_printf(ctx, "RsValue %s = rs_nil();\n", arg_temps[ai]);
              gen_expr(ctx, rhs->kids[ai + 1], arg_temps[ai]);
            }
            sb_init(&arr);
            sb_puts(&arr, "(RsValue[]){");
            for (ai = 0; ai < nargs - 1; ai++) {
              if (ai) sb_puts(&arr, ", ");
              sb_puts(&arr, arg_temps[ai]);
            }
            if (nargs > 1) sb_puts(&arr, ", ");
            sb_puts(&arr, lhs_tmp);
            sb_puts(&arr, "}");
            arr_expr = arr.data ? arr.data : gstrdup("NULL");
            gen_printf(ctx, "%s = rs_call(%s, %d, %s);\n", target, callee, nargs, arr_expr);
            free(arr_expr);
            free(arg_temps);
            return;
          }
          {
            char *callee = new_temp_name(ctx, "callee");
            gen_printf(ctx, "RsValue %s = rs_nil();\n", callee);
            gen_expr(ctx, rhs, callee);
            gen_printf(ctx, "RsValue %s = rs_nil();\n", lt);
            gen_expr(ctx, e->kids[0], lt);
            gen_printf(ctx, "%s = rs_call(%s, 1, (RsValue[]){%s});\n", target, callee, lt);
            return;
          }
        }
        if (strcmp(op, "|") == 0) { gen_printf(ctx, "%s = rs_nil();\n", target); return; }
        if (strcmp(op, ":") == 0) {
          gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt);
          gen_expr(ctx, e->kids[0], lt);
          gen_expr(ctx, e->kids[1], rt);
          gen_printf(ctx, "%s = rs_cons(%s, %s);\n", target, lt, rt);
          return;
        }
        if (strcmp(op, "==") == 0 || strcmp(op, "!=") == 0) {
          gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt);
          gen_expr(ctx, e->kids[0], lt);
          gen_expr(ctx, e->kids[1], rt);
          gen_printf(ctx, "%s = rs_bool(%srs_equal(%s, %s));\n", target, strcmp(op, "!=") == 0 ? "!" : "", lt, rt);
          return;
        }
        if (strcmp(op, "<") == 0 || strcmp(op, ">") == 0 || strcmp(op, "<=") == 0 || strcmp(op, ">=") == 0) {
          const char *cmp = strcmp(op, "<") == 0 ? "< 0" : strcmp(op, ">") == 0 ? "> 0" : strcmp(op, "<=") == 0 ? "<= 0" : ">= 0";
          gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt);
          gen_expr(ctx, e->kids[0], lt);
          gen_expr(ctx, e->kids[1], rt);
          gen_printf(ctx, "%s = rs_bool(rs_compare(%s, %s) %s);\n", target, lt, rt, cmp);
          return;
        }
        if (strcmp(op, "+") == 0 || strcmp(op, "-") == 0 || strcmp(op, "*") == 0 || strcmp(op, "/") == 0 ||
            strcmp(op, "%") == 0 || strcmp(op, "**") == 0 || strcmp(op, "++") == 0) {
          gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt);
          gen_expr(ctx, e->kids[0], lt);
          gen_expr(ctx, e->kids[1], rt);
          if (strcmp(op, "+") == 0) gen_printf(ctx, "%s = rs_add(%s, %s);\n", target, lt, rt);
          else gen_builtin2(ctx, op, lt, rt, target);
          return;
        }
        {
          FuncInfo *info = find_func_info(op);
          if (info) {
            char *ftmp = new_temp_name(ctx, "fnv");
            gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt, ftmp);
            gen_printf(ctx, "%s = rs_make_func(%d, NULL, 0);\n", ftmp, info->fn_id);
            gen_expr(ctx, e->kids[0], lt);
            gen_expr(ctx, e->kids[1], rt);
            gen_printf(ctx, "%s = rs_call(%s, 2, (RsValue[]){%s, %s});\n", target, ftmp, lt, rt);
            return;
          }
        }
        {
          gen_printf(ctx, "RsValue %s = rs_nil();\nRsValue %s = rs_nil();\n", lt, rt);
          gen_expr(ctx, e->kids[0], lt);
          gen_expr(ctx, e->kids[1], rt);
          gen_builtin2(ctx, op, lt, rt, target);
          return;
        }
      }
      gen_printf(ctx, "%s = rs_nil();\n", target);
      return;
  }
}

static void gen_stmt_seq(GenCtx *ctx, Node **stmts, int n, const char *target) {
  int saved_env = ctx->env->len;
  int i;
  if (n == 0) { gen_printf(ctx, "%s = rs_nil();\n", target); return; }
  for (i = 0; i < n; i++) {
    Node *e = stmts[i];
    int last = (i == n - 1);
    const char *dst = target;
    char *discard = NULL;
    ctx->unit = e->unit;
    gen_line_directive(ctx, e->line);
    if (!last) {
      discard = new_temp_name(ctx, "discard");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", discard);
      dst = discard;
    }
    if (e->kind == EX_BINDSTMT) {
      gen_let_binds(ctx, e->binds, e->nbinds);
      if (last) gen_printf(ctx, "%s = rs_nil();\n", target);
      continue;
    }
    if (e->kind == EX_VARDECL || e->kind == EX_VARMUT) {
      int boxed = names_contains(&ctx->boxed, e->text);
      char *cname = gen_declare_local(ctx, e->text, boxed);
      char *tmp = new_temp_name(ctx, "decl");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e->kids[0], tmp);
      if (boxed) gen_printf(ctx, "%s->value = %s;\n", cname, tmp);
      else gen_printf(ctx, "%s = %s;\n", cname, tmp);
      if (last) gen_printf(ctx, "%s = %s;\n", target, tmp);
      continue;
    }
    if (e->kind == EX_ASSIGN && !ctx->is_main) {
      VarInfo probe;
      if (!resolve_var(ctx, e->text, &probe)) {
        int boxed = names_contains(&ctx->boxed, e->text);
        char *cname = gen_declare_local(ctx, e->text, boxed);
        char *tmp = new_temp_name(ctx, "asgn");
        gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
        gen_expr(ctx, e->kids[0], tmp);
        if (boxed) gen_printf(ctx, "%s->value = %s;\n", cname, tmp);
        else gen_printf(ctx, "%s = %s;\n", cname, tmp);
        if (last) gen_printf(ctx, "%s = %s;\n", target, tmp);
        continue;
      }
    }
    if (e->kind == EX_STOREINDEX && e->kids[0]->kind == EX_VAR) {
      char *tmp = new_temp_name(ctx, "stored");
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e, tmp);
      gen_store_var(ctx, e->kids[0]->text, tmp, dst);
      continue;
    }
    if (e->kind == EX_STOREINDEX && e->kids[0]->kind == EX_GLOBAL) {
      char *tmp = new_temp_name(ctx, "stored");
      int idx = ensure_global(e->kids[0]->text);
      gen_printf(ctx, "RsValue %s = rs_nil();\n", tmp);
      gen_expr(ctx, e, tmp);
      gen_printf(ctx, "rs_globals[%d] = %s;\n", idx, tmp);
      if (last) gen_printf(ctx, "%s = %s;\n", target, tmp);
      continue;
    }
    gen_expr(ctx, e, dst);
  }
  ctx->env->len = saved_env;
}

static void collect_globals_expr(Node *e, int top_level) {
  int i;
  if (!e) return;
  if (e->kind == EX_GLOBAL && strcmp(e->text, "$write") != 0 && strcmp(e->text, "$stdout") != 0)
    ensure_global(e->text);
  if (e->kind == EX_GLOBALASSIGN) ensure_global(e->text);
  if (top_level && (e->kind == EX_ASSIGN || e->kind == EX_OPASSIGN || e->kind == EX_SET ||
                    e->kind == EX_VARDECL || e->kind == EX_VARMUT))
    ensure_global(e->text);
  if (e->kind == EX_LAMBDA) {
    collect_globals_expr(e->kids[0], 0);
    return;
  }
  for (i = 0; i < e->nkids; i++) collect_globals_expr(e->kids[i], top_level);
  for (i = 0; i < e->nbinds; i++) {
    int j;
    for (j = 0; j < e->binds[i]->nclauses; j++) {
      collect_globals_expr(e->binds[i]->clauses[j]->body, 0);
      if (e->binds[i]->clauses[j]->guard) collect_globals_expr(e->binds[i]->clauses[j]->guard, 0);
    }
  }
  for (i = 0; i < e->nalts; i++) {
    collect_globals_expr(e->alts[i]->body, 0);
    if (e->alts[i]->guard) collect_globals_expr(e->alts[i]->guard, 0);
  }
  for (i = 0; i < e->ngens; i++) collect_globals_expr(e->gens[i]->expr, top_level);
}

typedef struct {
  char *name;
  Clause **clauses;
  int nclauses;
  int cap;
  int is_func;
  int fn_id;
  int unit;
} TopGroup;

char *generate_c(Program *program) {
  TopGroup *groups = NULL;
  int ngroups = 0;
  int i, j;
  StrBuf user;
  char *result;
  size_t total;
  int main_id;
  build_unit_paths();
  gen_fns = NULL; gen_fn_count = 0; gen_fn_cap = 0;
  gen_globals = NULL; gen_global_count = 0; gen_global_cap = 0;
  gen_funcs = NULL; gen_func_count = 0; gen_func_cap = 0;
  ensure_global("$args");
  ensure_global("$ENV");
  for (i = 0; i < program->len; i++) {
    TopDecl *decl = &program->items[i];
    if (!decl->is_bind) {
      collect_globals_expr(decl->stmt, 1);
      continue;
    }
    {
      Bind *b = decl->bind;
      TopGroup *g = NULL;
      int k;
      if (!bind_is_function(b)) ensure_global(b->name);
      for (j = 0; j < ngroups; j++) {
        if (strcmp(groups[j].name, b->name) == 0 && groups[j].unit == decl->unit) { g = &groups[j]; break; }
      }
      if (!g) {
        groups = grealloc(groups, sizeof(TopGroup) * (ngroups + 1));
        g = &groups[ngroups++];
        memset(g, 0, sizeof(*g));
        g->name = gstrdup(b->name);
        g->fn_id = -1;
        g->unit = decl->unit;
      }
      for (k = 0; k < b->nclauses; k++) {
        if (g->nclauses >= g->cap) {
          g->cap = g->cap ? g->cap * 2 : 4;
          g->clauses = grealloc(g->clauses, sizeof(Clause *) * g->cap);
        }
        g->clauses[g->nclauses++] = b->clauses[k];
        collect_globals_expr(b->clauses[k]->body, 0);
        if (b->clauses[k]->guard) collect_globals_expr(b->clauses[k]->guard, 0);
      }
      if (bind_is_function(b)) g->is_func = 1;
    }
  }
  for (i = 0; i < ngroups; i++) {
    TopGroup *g = &groups[i];
    int overridden = 0;
    int q;
    for (q = 0; q < ngroups; q++) {
      if (q != i && strcmp(groups[q].name, g->name) == 0 && groups[q].unit > g->unit) { overridden = 1; break; }
    }
    if (overridden) continue;
    if (g->nclauses > 1) g->is_func = 1;
    if (g->is_func) {
      Bind tmp;
      int nclauses = 0;
      Clause **clauses;
      memset(&tmp, 0, sizeof(tmp));
      tmp.name = g->name;
      tmp.clauses = g->clauses;
      tmp.nclauses = g->nclauses;
      tmp.cap = g->cap;
      clauses = normalize_function_clauses(&tmp, &nclauses);
      g->fn_id = gen_new_fn(g->name, clauses, nclauses, nclauses ? clauses[0]->npats : 0, NULL, NULL, 0);
      gen_fns[g->fn_id].line = nclauses > 0 && clauses[0] ? clauses[0]->line : 0;
      gen_fns[g->fn_id].unit = g->unit;
      register_func(g->name, g->fn_id, 0);
    }
  }
  for (i = 0; i < ngroups; i++) {
    if (groups[i].is_func && groups[i].fn_id >= 0) generate_one_function(groups[i].fn_id);
  }
  {
    Node **main_stmts = NULL;
    int nmain = 0;
    Clause *main_clause;
    Clause **main_clauses;
    Node *main_body;
    for (i = 0; i < program->len; i++) {
      TopDecl *decl = &program->items[i];
      if (!decl->is_bind) {
        main_stmts = grealloc(main_stmts, sizeof(Node *) * (nmain + 1));
        main_stmts[nmain++] = decl->stmt;
      } else {
        TopGroup *g = NULL;
        for (j = 0; j < ngroups; j++) if (strcmp(groups[j].name, decl->bind->name) == 0) { g = &groups[j]; break; }
        if (g && !g->is_func) {
          Node *assign = node_new(EX_ASSIGN);
          assign->text = gstrdup(decl->bind->name);
          add_kid(assign, decl->bind->clauses[0]->body);
          assign->line = decl->bind->clauses[0]->line;
          assign->unit = decl->unit;
          main_stmts = grealloc(main_stmts, sizeof(Node *) * (nmain + 1));
          main_stmts[nmain++] = assign;
        }
      }
    }
    main_body = seq_node(main_stmts, nmain);
    main_clause = gmalloc(sizeof(Clause));
    memset(main_clause, 0, sizeof(*main_clause));
    main_clause->body = main_body;
    main_clause->line = nmain > 0 && main_stmts[0] ? main_stmts[0]->line : 0;
    main_clauses = gmalloc(sizeof(Clause *));
    main_clauses[0] = main_clause;
    main_id = gen_new_fn("<main>", main_clauses, 1, 0, NULL, NULL, 0);
    gen_fns[main_id].line = nmain > 0 && main_stmts[0] ? main_stmts[0]->line : 0;
    gen_fns[main_id].unit = nmain > 0 && main_stmts[0] ? main_stmts[0]->unit : 0;
    generate_one_function(main_id);
  }
  sb_init(&user);
  for (i = 0; i < gen_fn_count; i++)
    sb_printf(&user, "static RsValue rs_fn_%d(RsValue *args, int nargs, RsClosure *closure);\n", gen_fns[i].id);
  for (i = 0; i < gen_fn_count; i++) {
    sb_puts(&user, gen_fns[i].body_text ? gen_fns[i].body_text : "");
    sb_putc(&user, '\n');
  }
  {
    StrBuf tailbuf;
    sb_init(&tailbuf);
    sb_puts(&tailbuf, "#line 1 \"<generated>\"\n");
    sb_puts(&tailbuf, "RsCodeFn rs_code_table[] = {");
    for (i = 0; i < gen_fn_count; i++) {
      if (i) sb_puts(&tailbuf, ", ");
      sb_printf(&tailbuf, "rs_fn_%d", gen_fns[i].id);
    }
    sb_puts(&tailbuf, "};\n");
    sb_puts(&tailbuf, "int rs_code_arities[] = {");
    for (i = 0; i < gen_fn_count; i++) {
      if (i) sb_puts(&tailbuf, ", ");
      sb_printf(&tailbuf, "%d", gen_fns[i].arity);
    }
    sb_puts(&tailbuf, "};\n");
    sb_printf(&tailbuf, "int rs_code_count = %d;\n", gen_fn_count);
    sb_printf(&tailbuf,
      "int main(int argc, char **argv) {\n"
      "  const int rs_n_globals = %d;\n"
      "  rs_globals_count = rs_n_globals;\n"
      "  rs_globals = rs_xmalloc(sizeof(RsValue) * (rs_n_globals > 0 ? (size_t)rs_n_globals : 1));\n"
      "  for (int gi = 0; gi < rs_n_globals; gi++) rs_globals[gi] = rs_nil();\n"
      "  rs_init_globals(argc, argv);\n"
      "  rs_globals[0] = rs_args_list;\n"
      "  RsValue rs_main_fn = rs_make_func(%d, NULL, 0);\n"
      "  rs_call(rs_main_fn, 0, NULL);\n"
      "  return 0;\n"
      "}\n",
      gen_global_count, main_id);
    total = (size_t)native_runtime_c_len + user.len + tailbuf.len + 1;
    result = gmalloc(total + 1);
    memcpy(result, native_runtime_c, native_runtime_c_len);
    memcpy(result + native_runtime_c_len - 1, user.data ? user.data : "", user.len);
    memcpy(result + native_runtime_c_len - 1 + user.len, tailbuf.data ? tailbuf.data : "", tailbuf.len);
    result[native_runtime_c_len - 1 + user.len + tailbuf.len] = '\0';
  }
  return result;
}
