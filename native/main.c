#include "raskell.h"
#include "prelude_embed.h"

#if defined(_WIN32)
#define RS_HOST_WINDOWS 1
#elif defined(__APPLE__)
#define RS_HOST_MACOS 1
#else
#define RS_HOST_LINUX 1
#endif

#ifndef RS_HOST_WINDOWS
#include <sys/stat.h>
#include <unistd.h>
#endif

typedef struct {
  char *path;
  char *source;
} Unit;

static Unit *units;
static int unit_count;
static int unit_cap;

static void *xmalloc_main(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static void *xrealloc_main(void *ptr, size_t n) {
  void *p = realloc(ptr, n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static char *xstrdup_main(const char *s) {
  size_t n = strlen(s) + 1;
  char *copy = xmalloc_main(n);
  memcpy(copy, s, n);
  return copy;
}

static char *xstrndup_main(const char *s, size_t n) {
  char *copy = xmalloc_main(n + 1);
  memcpy(copy, s, n);
  copy[n] = '\0';
  return copy;
}

static char *read_entire_file(const char *path) {
  FILE *f = fopen(path, "rb");
  size_t cap = 16384, len = 0, n;
  char *buf;
  if (!f) return NULL;
  buf = xmalloc_main(cap);
  for (;;) {
    if (len + 4096 + 1 > cap) { cap *= 2; buf = xrealloc_main(buf, cap); }
    n = fread(buf + len, 1, 4096, f);
    if (n == 0) break;
    len += n;
  }
  fclose(f);
  buf[len] = '\0';
  return buf;
}

static int file_exists_main(const char *path) {
  FILE *f = fopen(path, "rb");
  if (f) { fclose(f); return 1; }
  return 0;
}

static char *path_dirname(const char *path) {
  const char *slash = strrchr(path, '/');
#ifdef _WIN32
  const char *back = strrchr(path, '\\');
  if (back && (!slash || back > slash)) slash = back;
#endif
  if (!slash) return xstrdup_main(".");
  if (slash == path) return xstrndup_main(path, 1);
  return xstrndup_main(path, (size_t)(slash - path));
}

static char *path_join(const char *a, const char *b) {
  size_t na = strlen(a), nb = strlen(b);
  char *out = xmalloc_main(na + nb + 2);
  int need_sep = na > 0 && a[na - 1] != '/' && a[na - 1] != '\\';
  memcpy(out, a, na);
  if (need_sep) out[na++] = '/';
  memcpy(out + na, b, nb + 1);
  return out;
}

static char *normalize_path(const char *path) {
  char *copy = xstrdup_main(path);
  char **parts = NULL;
  int nparts = 0, cap = 0, i;
  int absolute = (copy[0] == '/');
  char *save = NULL;
  char *tok = strtok_r(copy, "/\\", &save);
  char *out;
  size_t total = 1;
  while (tok) {
    if (strcmp(tok, ".") == 0) {
    } else if (strcmp(tok, "..") == 0) {
      if (nparts > 0 && strcmp(parts[nparts - 1], "..") != 0) nparts--;
      else if (!absolute) {
        if (nparts >= cap) { cap = cap ? cap * 2 : 16; parts = xrealloc_main(parts, sizeof(char *) * cap); }
        parts[nparts++] = tok;
      }
    } else {
      if (nparts >= cap) { cap = cap ? cap * 2 : 16; parts = xrealloc_main(parts, sizeof(char *) * cap); }
      parts[nparts++] = tok;
    }
    tok = strtok_r(NULL, "/\\", &save);
  }
  for (i = 0; i < nparts; i++) total += strlen(parts[i]) + 1;
  out = xmalloc_main(total + 1);
  out[0] = '\0';
  if (absolute) strcat(out, "/");
  for (i = 0; i < nparts; i++) {
    if (i) strcat(out, "/");
    strcat(out, parts[i]);
  }
  if (nparts == 0 && !absolute) strcat(out, ".");
  free(parts);
  free(copy);
  return out;
}

static int is_space_char(char c) { return c == ' ' || c == '\t' || c == '\r'; }

static const char *trim_left(const char *s) {
  while (is_space_char(*s)) s++;
  return s;
}

static int is_import_char(int c) {
  return isalnum((unsigned char)c) || c == '_' || c == '.' || c == '/' || c == '-';
}

static char *strip_directive_lines(const char *source) {
  size_t cap = strlen(source) + 1;
  char *out = xmalloc_main(cap);
  size_t len = 0;
  const char *p = source;
  out[0] = '\0';
  while (*p) {
    const char *line_end = strchr(p, '\n');
    size_t line_len = line_end ? (size_t)(line_end - p) : strlen(p);
    const char *t = trim_left(p);
    size_t tlen = line_end ? (size_t)(line_end - t) : strlen(t);
    (void)tlen;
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

static void collect_imports(const char *source, char ***imports_out, int *count_out) {
  char **imports = NULL;
  int n = 0;
  const char *p = source;
  while (*p) {
    const char *line_end = strchr(p, '\n');
    const char *t = trim_left(p);
    if (strncmp(t, "import ", 7) == 0) {
      const char *q = t + 7;
      while (is_space_char(*q)) q++;
      const char *start = q;
      while (is_import_char((unsigned char)*q)) q++;
      if (q > start) {
        imports = xrealloc_main(imports, sizeof(char *) * (n + 1));
        imports[n++] = xstrndup_main(start, (size_t)(q - start));
      }
    }
    if (!line_end) break;
    p = line_end + 1;
  }
  *imports_out = imports;
  *count_out = n;
}

static int unit_seen(const char *normalized_path) {
  int i;
  for (i = 0; i < unit_count; i++) {
    if (strcmp(units[i].path, normalized_path) == 0) return 1;
  }
  return 0;
}

static char *resolve_import_path(const char *from_dir, const char *name) {
  char *candidates[8];
  int nc = 0, i;
  const char *exts[] = {".rhs", ".rk", NULL};
  char with_ext[1024];
  if (strstr(name, ".rhs") || strstr(name, ".rk")) {
    candidates[nc++] = path_join(from_dir, name);
  } else {
    int e;
    for (e = 0; exts[e]; e++) {
      snprintf(with_ext, sizeof(with_ext), "%s%s", name, exts[e]);
      candidates[nc++] = path_join(from_dir, with_ext);
    }
    {
      char buf[1024];
      snprintf(buf, sizeof(buf), "%s/Main.rhs", name);
      candidates[nc++] = path_join(from_dir, buf);
      snprintf(buf, sizeof(buf), "%s/mod.rhs", name);
      candidates[nc++] = path_join(from_dir, buf);
    }
  }
  for (i = 0; i < nc; i++) {
    if (file_exists_main(candidates[i])) {
      char *norm = normalize_path(candidates[i]);
      int j;
      for (j = 0; j < nc; j++) free(candidates[j]);
      return norm;
    }
  }
  for (i = 0; i < nc; i++) free(candidates[i]);
  return NULL;
}

static void append_unit(char *path, char *source) {
  if (unit_count >= unit_cap) {
    unit_cap = unit_cap ? unit_cap * 2 : 16;
    units = xrealloc_main(units, sizeof(Unit) * unit_cap);
  }
  units[unit_count].path = path;
  units[unit_count].source = source;
  unit_count++;
}

static int load_module_recursive(const char *path);

static int load_module_recursive(const char *path) {
  char *normalized = normalize_path(path);
  char *source;
  char **imports = NULL;
  int nimports = 0, i;
  char *dir;
  if (unit_seen(normalized)) { free(normalized); return 1; }
  source = read_entire_file(path);
  if (!source) {
    fprintf(stderr, "error: cannot read %s\n", path);
    free(normalized);
    return 0;
  }
  collect_imports(source, &imports, &nimports);
  dir = path_dirname(path);
  for (i = 0; i < nimports; i++) {
    char *resolved = resolve_import_path(dir, imports[i]);
    if (!resolved) {
      fprintf(stderr, "error: cannot resolve import: %s\n", imports[i]);
      free(dir);
      for (i = 0; i < nimports; i++) free(imports[i]);
      free(imports);
      free(source);
      free(normalized);
      return 0;
    }
    if (!load_module_recursive(resolved)) {
      free(resolved);
      free(dir);
      for (i = 0; i < nimports; i++) free(imports[i]);
      free(imports);
      free(source);
      free(normalized);
      return 0;
    }
    free(resolved);
  }
  for (i = 0; i < nimports; i++) free(imports[i]);
  free(imports);
  source = strip_directive_lines(source);
  append_unit(normalized, source);
  free(dir);
  return 1;
}

static char *assemble_units(void) {
  size_t total = 1;
  char *out;
  int i;
  for (i = 0; i < unit_count; i++) total += strlen(units[i].source) + 3;
  out = xmalloc_main(total);
  out[0] = '\0';
  for (i = 0; i < unit_count; i++) {
    if (i) strcat(out, ";\n");
    strcat(out, units[i].source);
    strcat(out, "\n");
  }
  return out;
}

static const char *host_target_name(void) {
#ifdef RS_HOST_WINDOWS
  return "windows";
#elif defined(RS_HOST_MACOS)
  return "macos";
#else
  return "linux";
#endif
}

static int starts_with_text(const char *s, const char *prefix) {
  return strncmp(s, prefix, strlen(prefix)) == 0;
}

static void append_quoted(char *out, size_t cap, const char *s) {
  size_t len = strlen(out);
  len += (size_t)snprintf(out + len, cap - len, "\"");
  while (*s && len + 4 < cap) {
    if (*s == '"' || *s == '\\') { out[len++] = '\\'; out[len++] = *s; out[len] = '\0'; }
    else if (*s == '\n') { out[len++] = '\\'; out[len++] = 'n'; out[len] = '\0'; }
    else { out[len++] = *s; out[len] = '\0'; }
    s++;
  }
  if (len + 2 < cap) { out[len++] = '"'; out[len] = '\0'; }
}

static void append_word(char *out, size_t cap, const char *s) {
  size_t len = strlen(out);
  if (len && len + 1 < cap) { out[len++] = ' '; out[len] = '\0'; }
  append_quoted(out, cap, s);
}

static const char *default_compiler_for(const char *target, const char *arch, int *is_msvc) {
  *is_msvc = 0;
#ifdef RS_HOST_WINDOWS
  if (strcmp(target, "windows") == 0 || strcmp(target, "host") == 0) {
    const char *env_cc = getenv("CC");
    if (env_cc) return env_cc;
    *is_msvc = 1;
    return "cl";
  }
#else
  (void)arch;
#endif
  if (strcmp(target, "windows") == 0) {
    if (arch && (strcmp(arch, "arm64") == 0 || strcmp(arch, "aarch64") == 0)) return "aarch64-w64-mingw32-gcc";
    return "x86_64-w64-mingw32-gcc";
  }
  if (strcmp(target, "macos") == 0) return "clang";
  {
    const char *env_cc = getenv("CC");
    if (env_cc) return env_cc;
    return "cc";
  }
}

static int run_compile_command(const char *cc, const char *target, const char *arch, const char *gen_path, const char *output, const char *source_text) {
  char cmd[16384];
  int is_msvc = 0;
  int need_sqlite = strstr(source_text, "sqlite_") != NULL;
  int need_ssl = strstr(source_text, "http_") != NULL || strstr(source_text, "https://") != NULL;
  const char *compiler = cc ? cc : default_compiler_for(target, arch, &is_msvc);
  cmd[0] = '\0';
  if (is_msvc) {
    append_word(cmd, sizeof(cmd), compiler);
    append_word(cmd, sizeof(cmd), "/nologo");
    append_word(cmd, sizeof(cmd), "/O2");
    append_word(cmd, sizeof(cmd), "/std:c11");
    {
      char flag[4096];
      snprintf(flag, sizeof(flag), "/Fe:%s", output);
      append_word(cmd, sizeof(cmd), flag);
    }
    append_word(cmd, sizeof(cmd), gen_path);
    append_word(cmd, sizeof(cmd), "ws2_32.lib");
    if (need_sqlite) append_word(cmd, sizeof(cmd), "sqlite3.lib");
    if (need_ssl) append_word(cmd, sizeof(cmd), "libcrypto.lib");
  } else {
    append_word(cmd, sizeof(cmd), compiler);
    if (strcmp(target, "macos") == 0 && strcmp(host_target_name(), "macos") != 0) {
      const char *triple = (arch && strcmp(arch, "x86_64") == 0) ? "x86_64-apple-darwin" : "arm64-apple-darwin";
      char flag[256];
      snprintf(flag, sizeof(flag), "-target");
      append_word(cmd, sizeof(cmd), flag);
      append_word(cmd, sizeof(cmd), triple);
    }
    append_word(cmd, sizeof(cmd), "-O2");
    append_word(cmd, sizeof(cmd), "-std=c99");
    if (need_sqlite) append_word(cmd, sizeof(cmd), "-DRS_HAVE_SQLITE");
    if (need_ssl) append_word(cmd, sizeof(cmd), "-DRS_HAVE_OPENSSL");
    append_word(cmd, sizeof(cmd), "-o");
    append_word(cmd, sizeof(cmd), output);
    append_word(cmd, sizeof(cmd), gen_path);
    if (strcmp(target, "windows") == 0) append_word(cmd, sizeof(cmd), "-lws2_32");
    else append_word(cmd, sizeof(cmd), "-pthread");
    append_word(cmd, sizeof(cmd), "-lm");
    if (need_sqlite) append_word(cmd, sizeof(cmd), "-lsqlite3");
    if (need_ssl) { append_word(cmd, sizeof(cmd), "-lssl"); append_word(cmd, sizeof(cmd), "-lcrypto"); }
  }
  {
    int rc = system(cmd);
    if (rc != 0) {
      fprintf(stderr, "error: compilation failed (command: %s)\n", cmd);
      return 0;
    }
  }
  return 1;
}

static char *strip_extension_dup(const char *path) {
  const char *dot = strrchr(path, '.');
  const char *slash = strrchr(path, '/');
#ifdef _WIN32
  const char *back = strrchr(path, '\\');
  if (back && (!slash || back > slash)) slash = back;
#endif
  if (dot && (!slash || dot > slash)) return xstrndup_main(path, (size_t)(dot - path));
  return xstrdup_main(path);
}

static void print_usage(FILE *out) {
  fputs("raskellcc - Raskell native compiler\n", out);
  fputs("usage: raskellcc [options] <input.rhs> [...]\n", out);
  fputs("options:\n", out);
  fputs("  --target <linux|macos|windows|host>  target platform (default: host)\n", out);
  fputs("  --arch <arm64|x86_64>                 target architecture for cross builds\n", out);
  fputs("  --cc <compiler>                       C compiler to use\n", out);
  fputs("  -o <output>                           output executable (default: <input>.out, .exe on Windows)\n", out);
  fputs("  --emit-c                              write generated C instead of compiling\n", out);
  fputs("  --keep-c                              keep the generated C file\n", out);
  fputs("  --version                             print version\n", out);
  fputs("  --help                                print this help\n", out);
}

int main(int argc, char **argv) {
  const char *target = "host";
  const char *arch = NULL;
  const char *cc = NULL;
  const char *output = NULL;
  int emit_c = 0;
  int keep_c = 0;
  char **inputs = NULL;
  int ninputs = 0;
  int i;
  units = NULL;
  unit_count = 0;
  unit_cap = 0;
  for (i = 1; i < argc; i++) {
    char *arg = argv[i];
    if (strcmp(arg, "--help") == 0 || strcmp(arg, "-h") == 0) { print_usage(stdout); return 0; }
    if (strcmp(arg, "--version") == 0 || strcmp(arg, "-v") == 0) { puts("raskellcc 1.3.0"); return 0; }
    if (strcmp(arg, "--target") == 0) {
      if (++i >= argc) { fputs("error: --target needs a value\n", stderr); return 1; }
      target = argv[i];
      continue;
    }
    if (strcmp(arg, "--arch") == 0) {
      if (++i >= argc) { fputs("error: --arch needs a value\n", stderr); return 1; }
      arch = argv[i];
      continue;
    }
    if (strcmp(arg, "--cc") == 0) {
      if (++i >= argc) { fputs("error: --cc needs a value\n", stderr); return 1; }
      cc = argv[i];
      continue;
    }
    if (strcmp(arg, "-o") == 0) {
      if (++i >= argc) { fputs("error: -o needs a value\n", stderr); return 1; }
      output = argv[i];
      continue;
    }
    if (strcmp(arg, "--emit-c") == 0) { emit_c = 1; continue; }
    if (strcmp(arg, "--keep-c") == 0) { keep_c = 1; continue; }
    if (arg[0] == '-' && arg[1] != '\0') {
      fprintf(stderr, "error: unknown option %s\n", arg);
      return 1;
    }
    inputs = xrealloc_main(inputs, sizeof(char *) * (ninputs + 1));
    inputs[ninputs++] = arg;
  }
  if (ninputs == 0) {
    print_usage(stderr);
    return 1;
  }
  if (strcmp(target, "host") == 0) target = host_target_name();
  {
    char *prelude = xstrndup_main((const char *)native_prelude_rhs, native_prelude_rhs_len - 1);
    char *stripped = strip_directive_lines(prelude);
    append_unit(xstrdup_main("<prelude>"), stripped);
    free(prelude);
  }
  for (i = 0; i < ninputs; i++) {
    if (!load_module_recursive(inputs[i])) return 1;
  }
  {
    char *source = assemble_units();
    Program program;
    int u;
    program.items = NULL;
    program.len = 0;
    program.cap = 0;
    for (u = 0; u < unit_count; u++) {
      TokenList tokens = lex_source(units[u].source);
      Program up = parse_program(&tokens);
      int k;
      for (k = 0; k < up.len; k++) {
        TopDecl d = up.items[k];
        d.unit = u;
        if (program.len >= program.cap) {
          program.cap = program.cap ? program.cap * 2 : 64;
          program.items = realloc(program.items, sizeof(TopDecl) * (size_t)program.cap);
          if (!program.items) { fputs("out of memory\n", stderr); exit(1); }
        }
        program.items[program.len++] = d;
      }
    }
    char *generated = generate_c(&program);
    char *out_path;
    if (output) out_path = xstrdup_main(output);
    else {
      char *stem = strip_extension_dup(inputs[0]);
      size_t need = strlen(stem) + 16;
      out_path = xmalloc_main(need);
      if (strcmp(target, "windows") == 0) snprintf(out_path, need, "%s.exe", stem);
      else if (emit_c) snprintf(out_path, need, "%s.c", stem);
      else snprintf(out_path, need, "%s.out", stem);
      free(stem);
    }
    if (emit_c) {
      FILE *f = fopen(out_path, "wb");
      if (!f) { fprintf(stderr, "error: cannot write %s\n", out_path); return 1; }
      fwrite(generated, 1, strlen(generated), f);
      fclose(f);
      printf("wrote %s\n", out_path);
      return 0;
    }
    {
      size_t gen_len = strlen(out_path) + 32;
      char *gen_path = xmalloc_main(gen_len);
      FILE *f;
      snprintf(gen_path, gen_len, "%s.raskell.c", out_path);
      f = fopen(gen_path, "wb");
      if (!f) { fprintf(stderr, "error: cannot write %s\n", gen_path); return 1; }
      fwrite(generated, 1, strlen(generated), f);
      fclose(f);
      if (!run_compile_command(cc, target, arch, gen_path, out_path, source)) return 1;
      if (!keep_c) remove(gen_path);
      printf("built %s\n", out_path);
      return 0;
    }
  }
}
