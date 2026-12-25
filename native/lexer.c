#include "raskell.h"

static const char *scan_ptr;
static const char *scan_source;
static int scan_line;
static int scan_col;
static int scan_space;
static int scan_at_start;

const char *lex_source_text(void) {
  return scan_source;
}

static void *xmalloc(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static void *xrealloc(void *ptr, size_t n) {
  void *p = realloc(ptr, n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static char *xstrdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *copy = xmalloc(n);
  memcpy(copy, s, n);
  return copy;
}

static char *xstrndup(const char *s, size_t n) {
  char *copy = xmalloc(n + 1);
  memcpy(copy, s, n);
  copy[n] = '\0';
  return copy;
}

static int starts_with(const char *s, const char *prefix) {
  return strncmp(s, prefix, strlen(prefix)) == 0;
}

static TokenList *active_tokens;

static void push_token(Token *tok) {
  if (active_tokens->len >= active_tokens->cap) {
    active_tokens->cap = active_tokens->cap ? active_tokens->cap * 2 : 128;
    active_tokens->items = xrealloc(active_tokens->items, sizeof(Token) * active_tokens->cap);
  }
  active_tokens->items[active_tokens->len++] = *tok;
}

static void advance_one(void) {
  if (*scan_ptr == '\n') { scan_line++; scan_col = 1; scan_ptr++; }
  else if (*scan_ptr) { scan_col++; scan_ptr++; }
}

static void advance_count(int n) {
  int i;
  for (i = 0; i < n && *scan_ptr; i++) advance_one();
}

static int is_ident_start(int c) { return c == '_' || isalpha((unsigned char)c); }
static int is_ident_char(int c) { return c == '_' || isalnum((unsigned char)c); }

static void span_ident(const char **out_end) {
  while (is_ident_char((unsigned char)*scan_ptr)) advance_one();
  if (*scan_ptr == '?' || *scan_ptr == '!') advance_one();
  *out_end = scan_ptr;
}

static const char *scan_interp(const char *p, const char **end_out);

static const char *skip_quoted_raw(const char *p, int quote) {
  while (*p) {
    if (*p == '\\' && p[1]) { p += 2; continue; }
    if (quote == '"' && p[0] == '#' && p[1] == '{') {
      const char *end = NULL;
      p = scan_interp(p + 2, &end);
      continue;
    }
    if (*p == quote) return p + 1;
    p++;
  }
  fprintf(stderr, "line %d, column %d: unterminated string\n", scan_line, scan_col);
  exit(1);
}

static const char *scan_interp(const char *p, const char **end_out) {
  int depth = 1;
  while (*p) {
    if (*p == '"') { p = skip_quoted_raw(p + 1, '"'); continue; }
    if (*p == '\'') { p = skip_quoted_raw(p + 1, '\''); continue; }
    if (*p == '{') depth++;
    else if (*p == '}') {
      depth--;
      if (depth == 0) { *end_out = p; return p + 1; }
    }
    p++;
  }
  fprintf(stderr, "line %d, column %d: unterminated interpolation\n", scan_line, scan_col);
  exit(1);
}

typedef struct {
  char *data;
  size_t len;
  size_t cap;
} TextBuf;

static void buf_push(TextBuf *b, char c) {
  if (b->len + 2 > b->cap) {
    b->cap = b->cap ? b->cap * 2 : 32;
    b->data = xrealloc(b->data, b->cap);
  }
  b->data[b->len++] = c;
  b->data[b->len] = '\0';
}

static void parts_push(Token *tok, int interp, const char *text) {
  tok->parts = xrealloc(tok->parts, sizeof(StrPart) * (tok->nparts + 1));
  tok->parts[tok->nparts].interp = interp;
  tok->parts[tok->nparts].text = xstrdup(text);
  tok->nparts++;
}

static void lex_number(void) {
  const char *start = scan_ptr;
  int start_line = scan_line;
  int start_col = scan_col;
  int sp = scan_space;
  Token tok;
  memset(&tok, 0, sizeof(tok));
  tok.line = start_line; tok.col = start_col; tok.space_before = sp;
  if (starts_with(scan_ptr, "0x") || starts_with(scan_ptr, "0X")) {
    advance_count(2);
    while (isxdigit((unsigned char)*scan_ptr) || *scan_ptr == '_') advance_one();
    tok.kind = TK_INT;
    tok.text = xstrndup(start, scan_ptr - start);
    char *clean = xmalloc(strlen(tok.text) + 1);
    int j = 0, i;
    for (i = 0; tok.text[i]; i++) if (tok.text[i] != '_') clean[j++] = tok.text[i];
    clean[j] = '\0';
    tok.ival = (int64_t)strtoull(clean + 2, NULL, 16);
    free(clean);
    push_token(&tok);
    return;
  }
  int is_float = 0;
  if (starts_with(scan_ptr, "0b") || starts_with(scan_ptr, "0B")) {
    advance_count(2);
    while (*scan_ptr == '0' || *scan_ptr == '1' || *scan_ptr == '_') advance_one();
    tok.kind = TK_INT;
    tok.text = xstrndup(start, scan_ptr - start);
    char *clean = xmalloc(strlen(tok.text) + 1);
    int j = 0, i;
    for (i = 0; tok.text[i]; i++) if (tok.text[i] != '_') clean[j++] = tok.text[i];
    clean[j] = '\0';
    tok.ival = (int64_t)strtoull(clean + 2, NULL, 2);
    free(clean);
    push_token(&tok);
    return;
  }
  if (starts_with(scan_ptr, "0o") || starts_with(scan_ptr, "0O")) {
    advance_count(2);
    while ((*scan_ptr >= '0' && *scan_ptr <= '7') || *scan_ptr == '_') advance_one();
    tok.kind = TK_INT;
    tok.text = xstrndup(start, scan_ptr - start);
    char *clean = xmalloc(strlen(tok.text) + 1);
    int j = 0, i;
    for (i = 0; tok.text[i]; i++) if (tok.text[i] != '_') clean[j++] = tok.text[i];
    clean[j] = '\0';
    tok.ival = (int64_t)strtoull(clean + 2, NULL, 8);
    free(clean);
    push_token(&tok);
    return;
  }
  while (isdigit((unsigned char)*scan_ptr) || *scan_ptr == '_') advance_one();
  if (scan_ptr[0] == '.' && isdigit((unsigned char)scan_ptr[1]) && !(scan_ptr[1] == '.' )) {
    is_float = 1;
    advance_one();
    while (isdigit((unsigned char)*scan_ptr) || *scan_ptr == '_') advance_one();
  }
  if (*scan_ptr == 'e' || *scan_ptr == 'E') {
    const char *q = scan_ptr + 1;
    if (*q == '+' || *q == '-') q++;
    if (isdigit((unsigned char)*q)) {
      is_float = 1;
      advance_one();
      if (*scan_ptr == '+' || *scan_ptr == '-') advance_one();
      while (isdigit((unsigned char)*scan_ptr)) advance_one();
    }
  }
  tok.text = xstrndup(start, scan_ptr - start);
  char *clean = xmalloc(strlen(tok.text) + 1);
  int j = 0, i;
  for (i = 0; tok.text[i]; i++) if (tok.text[i] != '_') clean[j++] = tok.text[i];
  clean[j] = '\0';
  if (is_float) { tok.kind = TK_FLOAT; tok.fval = strtod(clean, NULL); }
  else { tok.kind = TK_INT; tok.ival = (int64_t)strtoll(clean, NULL, 10); }
  free(clean);
  push_token(&tok);
}

static void lex_string(int quote) {
  int start_line = scan_line;
  int start_col = scan_col;
  int sp = scan_space;
  Token tok;
  memset(&tok, 0, sizeof(tok));
  tok.kind = TK_STR;
  tok.line = start_line; tok.col = start_col; tok.space_before = sp;
  advance_one();
  TextBuf buf;
  int closed = 0;
  memset(&buf, 0, sizeof(buf));
  while (*scan_ptr) {
    if (*scan_ptr == quote) {
      advance_one();
      closed = 1;
      if (buf.len) {
        parts_push(&tok, 0, buf.data ? buf.data : "");
        free(buf.data);
        memset(&buf, 0, sizeof(buf));
      }
      break;
    }
    if (quote == '"' && scan_ptr[0] == '#' && scan_ptr[1] == '{') {
      if (buf.len) {
        parts_push(&tok, 0, buf.data);
        free(buf.data);
        memset(&buf, 0, sizeof(buf));
      }
      const char *inner_start = scan_ptr + 2;
      const char *inner_end = NULL;
      const char *after = scan_interp(inner_start, &inner_end);
      char *inner = xstrndup(inner_start, inner_end - inner_start);
      parts_push(&tok, 1, inner);
      free(inner);
      while (scan_ptr < after) advance_one();
      continue;
    }
    if (*scan_ptr == '\\' && scan_ptr[1]) {
      advance_one();
      char e = *scan_ptr;
      advance_one();
      if (quote == '\'') {
        if (e == '\'' || e == '\\') buf_push(&buf, e);
        else { buf_push(&buf, '\\'); buf_push(&buf, e); }
      } else {
        if (e == 'n') buf_push(&buf, '\n');
        else if (e == 't') buf_push(&buf, '\t');
        else if (e == 'r') buf_push(&buf, '\r');
        else if (e == '0') buf_push(&buf, '\0');
        else buf_push(&buf, e);
      }
      continue;
    }
    buf_push(&buf, *scan_ptr);
    advance_one();
  }
  if (!closed) {
    fprintf(stderr, "line %d: unterminated string (opened at column %d)\n", start_line, start_col);
    exit(1);
  }
  if (buf.data) {
    if (buf.len) parts_push(&tok, 0, buf.data);
    free(buf.data);
  }
  if (tok.nparts == 0) parts_push(&tok, 0, "");
  push_token(&tok);
}

static const char *multi_ops[] = {
  "...", "..", "->", "<-", "++", "==", "/=", "!=", "<=", ">=", "&&", "||",
  "|>", "=>", "+=", "-=", "*=", "%=", "**", "<<", ">>", "::", ":=", "?:", NULL
};

static void lex_one(void) {
  Token tok;
  memset(&tok, 0, sizeof(tok));
  tok.line = scan_line;
  tok.col = scan_col;
  tok.space_before = scan_space;
  unsigned char c = (unsigned char)*scan_ptr;
  if (isdigit(c)) { lex_number(); return; }
  if (c == '.' && isdigit((unsigned char)scan_ptr[1])) {
    advance_one();
    tok.kind = TK_FLOAT;
    const char *start = scan_ptr - 1;
    while (isdigit((unsigned char)*scan_ptr) || *scan_ptr == '_') advance_one();
    tok.text = xstrndup(start, scan_ptr - start);
    tok.fval = strtod(tok.text, NULL);
    push_token(&tok);
    return;
  }
  if (c == '"' || c == '\'') { lex_string(c); return; }
  if (c == '$' && is_ident_start((unsigned char)scan_ptr[1])) {
    const char *start = scan_ptr;
    advance_one();
    const char *end = NULL;
    span_ident(&end);
    tok.kind = TK_GLOBAL;
    tok.text = xstrndup(start, scan_ptr - start);
    push_token(&tok);
    return;
  }
  if (c == '@' && is_ident_start((unsigned char)scan_ptr[1])) {
    const char *start = scan_ptr;
    advance_one();
    const char *end = NULL;
    span_ident(&end);
    tok.kind = TK_GLOBAL;
    tok.text = xstrndup(start, scan_ptr - start);
    push_token(&tok);
    return;
  }
  if (c == ':' && scan_space && is_ident_start((unsigned char)scan_ptr[1]) && !starts_with(scan_ptr, "::")) {
    advance_one();
    const char *start = scan_ptr;
    const char *end = NULL;
    span_ident(&end);
    tok.kind = TK_SYM;
    tok.text = xstrndup(start, scan_ptr - start);
    push_token(&tok);
    return;
  }
  if (c == '.' && is_ident_start((unsigned char)scan_ptr[1])) {
    tok.kind = TK_DOT;
    tok.tight = (!scan_space && !(scan_ptr[1] == ' ' || scan_ptr[1] == '\t')) ? 1 : 0;
    tok.text = xstrdup(".");
    advance_one();
    push_token(&tok);
    return;
  }
  if (is_ident_start(c)) {
    const char *start = scan_ptr;
    const char *end = NULL;
    span_ident(&end);
    tok.text = xstrndup(start, scan_ptr - start);
    tok.kind = isupper((unsigned char)tok.text[0]) ? TK_TYPE : TK_IDENT;
    push_token(&tok);
    return;
  }
  if (c == '`') {
    advance_one();
    const char *start = scan_ptr;
    while (*scan_ptr && *scan_ptr != '`') advance_one();
    if (!*scan_ptr) { fprintf(stderr, "line %d, column %d: unterminated backtick operator\n", tok.line, tok.col); exit(1); }
    size_t n = scan_ptr - start;
    char *name = xstrndup(start, n);
    size_t total = n + 3;
    tok.text = xmalloc(total);
    tok.text[0] = '`';
    memcpy(tok.text + 1, name, n);
    tok.text[1 + n] = '`';
    tok.text[2 + n] = '\0';
    free(name);
    tok.kind = TK_OP;
    advance_one();
    push_token(&tok);
    return;
  }
  if (c == '\\') {
    tok.kind = TK_OP;
    tok.text = xstrdup("\\");
    advance_one();
    push_token(&tok);
    return;
  }
  if (c == ':' && scan_ptr[1] == ':') {
    tok.kind = TK_OP; tok.text = xstrdup("::"); advance_count(2); push_token(&tok); return;
  }
  if (c == ':' && scan_ptr[1] == '=') {
    tok.kind = TK_OP; tok.text = xstrdup(":="); advance_count(2); push_token(&tok); return;
  }
  if (strchr("()[]{},:", c)) {
    tok.kind = TK_PUNCT;
    tok.text = xstrndup(scan_ptr, 1);
    advance_one();
    push_token(&tok);
    return;
  }
  int i;
  for (i = 0; multi_ops[i]; i++) {
    if (starts_with(scan_ptr, multi_ops[i])) {
      tok.kind = TK_OP;
      tok.text = xstrdup(multi_ops[i]);
      advance_count(strlen(multi_ops[i]));
      push_token(&tok);
      return;
    }
  }
  if (strchr("+-*/%=<>!&|^~.", c)) {
    tok.kind = TK_OP;
    tok.text = xstrndup(scan_ptr, 1);
    advance_one();
    push_token(&tok);
    return;
  }
  fprintf(stderr, "line %d, column %d: unexpected character '%c'\n", scan_line, scan_col, c);
  exit(1);
}

TokenList lex_source(const char *source) {
  TokenList tokens_out;
  memset(&tokens_out, 0, sizeof(tokens_out));
  active_tokens = &tokens_out;
  scan_ptr = source;
  scan_source = source;
  scan_line = 1;
  scan_col = 1;
  scan_space = 0;
  scan_at_start = 1;
  while (*scan_ptr) {
    char c = *scan_ptr;
    if (c == ' ' || c == '\t') { scan_space = 1; scan_col++; scan_ptr++; continue; }
    if (c == '\r') { scan_ptr++; continue; }
    if (c == '\n' || c == ';') {
      Token tok;
      memset(&tok, 0, sizeof(tok));
      tok.kind = TK_NEWLINE;
      tok.line = scan_line; tok.col = scan_col; tok.space_before = scan_space;
      tok.semi = (c == ';');
      push_token(&tok);
      if (c == '\n') { scan_line++; scan_col = 1; scan_at_start = 1; }
      else scan_at_start = 0;
      scan_space = 1;
      if (c == ';') scan_col++;
      scan_ptr++;
      continue;
    }
    if (scan_at_start && starts_with(scan_ptr, "=begin")) {
      const char *p = scan_ptr;
      while (*p && !(p[0] == '\n' && starts_with(p + 1, "=end"))) p++;
      if (!*p) { fprintf(stderr, "line %d, column %d: unterminated =begin block\n", scan_line, scan_col); exit(1); }
      scan_ptr = p + 4;
      scan_at_start = 0;
      continue;
    }
    if (scan_ptr[0] == '-' && scan_ptr[1] == '-' &&
        (scan_ptr[2] == '\0' || scan_ptr[2] == ' ' || scan_ptr[2] == '\t' || scan_ptr[2] == '\n' ||
         !strchr("+=<>", scan_ptr[2]))) {
      while (*scan_ptr && *scan_ptr != '\n') { scan_col++; scan_ptr++; }
      continue;
    }
    if (c == '#') {
      while (*scan_ptr && *scan_ptr != '\n') { scan_col++; scan_ptr++; }
      continue;
    }
    lex_one();
    scan_space = 0;
    scan_at_start = 0;
  }
  Token eof;
  memset(&eof, 0, sizeof(eof));
  eof.kind = TK_EOF; eof.line = scan_line; eof.col = 1; eof.space_before = 1;
  push_token(&eof);
  return tokens_out;
}

void token_list_free(TokenList *list) {
  int i, j;
  for (i = 0; i < list->len; i++) {
    free(list->items[i].text);
    for (j = 0; j < list->items[i].nparts; j++) free(list->items[i].parts[j].text);
    free(list->items[i].parts);
  }
  free(list->items);
  list->items = NULL;
  list->len = list->cap = 0;
}
