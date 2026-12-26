#include "raskell.h"

extern const char *lex_source_text(void);

static TokenList *cur_tokens;
static int cur_pos;
static const char *cur_source;
static int parser_unit_index = -1;
static int line_hint = 0;
static const char **parser_unit_sources = NULL;
static int parser_unit_source_count = 0;
static int parser_unit_source_cap = 0;

int raskell_parser_units_parsed(void) {
  return parser_unit_index + 1;
}

const char *raskell_parser_unit_source(int idx) {
  if (idx < 0 || idx >= parser_unit_source_count) return NULL;
  return parser_unit_sources[idx];
}

static void *pmalloc(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static void *prealloc(void *ptr, size_t n) {
  void *p = realloc(ptr, n ? n : 1);
  if (!p) { fputs("out of memory\n", stderr); exit(1); }
  return p;
}

static char *pstrdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *copy = pmalloc(n);
  memcpy(copy, s, n);
  return copy;
}

static char *pstrndup(const char *s, size_t n) {
  char *copy = pmalloc(n + 1);
  memcpy(copy, s, n);
  copy[n] = '\0';
  return copy;
}

static const char *parser_line_slice(int line_no, const char **end_out) {
  const char *src = cur_source;
  const char *line_start;
  const char *line_end;
  size_t i;
  if (!src || line_no < 1) return NULL;
  line_start = src;
  for (i = 0; i < (size_t)(line_no - 1); i++) {
    const char *nl = strchr(line_start, '\n');
    if (!nl) return NULL;
    line_start = nl + 1;
  }
  line_end = line_start;
  while (*line_end && *line_end != '\n' && *line_end != '\r') line_end++;
  *end_out = line_end;
  return line_start;
}

static void parser_show_caret(Token *t) {
  const char *line_start;
  const char *line_end;
  size_t line_len;
  size_t caret;
  size_t i;
  int line_no;
  if (!t) return;
  line_no = t->line;
  if (line_no < 1) return;
  line_start = parser_line_slice(line_no, &line_end);
  if (!line_start) return;
  line_len = (size_t)(line_end - line_start);
  if (line_len == 0 && t->kind == TK_EOF) {
    int back;
    for (back = 1; back <= 10 && line_no - back >= 1; back++) {
      const char *alt_start = parser_line_slice(line_no - back, &line_end);
      if (!alt_start) break;
      if (line_end > alt_start) { line_start = alt_start; line_no -= back; break; }
    }
    if (line_end <= line_start) return;
    line_len = (size_t)(line_end - line_start);
  }
  if (line_len == 0) return;
  caret = t->col > 0 ? (size_t)(t->col - 1) : 0;
  if (caret >= line_len) caret = line_len - 1;
  fprintf(stderr, "  | ");
  for (i = 0; i < line_len; i++) fputc((int)(unsigned char)line_start[i], stderr);
  fputc('\n', stderr);
  fprintf(stderr, "  | ");
  for (i = 0; i < caret; i++) fputc(' ', stderr);
  fputc('^', stderr);
  fputc('\n', stderr);
}

static int ident_is_keyword(const char *s);

static void parser_fail_at(Token *t, const char *message) {
  if (t && t->text && t->kind != TK_NEWLINE && t->kind != TK_EOF)
    fprintf(stderr, "line %d: %s near '%s'\n", t->line, message, t->text);
  else
    fprintf(stderr, "line %d: %s\n", t ? t->line : 0, message);
  parser_show_caret(t);
  if (t && t->text && (t->kind == TK_IDENT || t->kind == TK_TYPE) &&
      strncmp(message, "expected", 8) == 0 && ident_is_keyword(t->text))
    fprintf(stderr, "note: '%s' is a reserved keyword\n", t->text);
  exit(1);
}

void parser_fail(const char *message) {
  Token *t = &cur_tokens->items[cur_pos < cur_tokens->len ? cur_pos : cur_tokens->len - 1];
  parser_fail_at(t, message);
}

Node *node_new(ExprKind kind) {
  Node *n = pmalloc(sizeof(Node));
  memset(n, 0, sizeof(Node));
  n->kind = kind;
  n->line = line_hint;
  n->unit = parser_unit_index;
  return n;
}

static Node *node_text(ExprKind kind, const char *text) {
  Node *n = node_new(kind);
  n->text = pstrdup(text ? text : "");
  return n;
}

void add_kid(Node *parent, Node *child) {
  if (parent->nkids >= parent->capkids) {
    parent->capkids = parent->capkids ? parent->capkids * 2 : 8;
    parent->kids = prealloc(parent->kids, sizeof(Node *) * parent->capkids);
  }
  parent->kids[parent->nkids++] = child;
}

static Node *node1(ExprKind kind, Node *a) {
  Node *n = node_new(kind);
  add_kid(n, a);
  return n;
}

static Node *node2(ExprKind kind, Node *a, Node *b) {
  Node *n = node_new(kind);
  add_kid(n, a);
  add_kid(n, b);
  return n;
}

static Pattern *pat_new(PatternKind kind) {
  Pattern *p = pmalloc(sizeof(Pattern));
  memset(p, 0, sizeof(Pattern));
  p->kind = kind;
  return p;
}

static void pat_add(Pattern *parent, Pattern *child) {
  parent->subs = prealloc(parent->subs, sizeof(Pattern *) * (parent->nsubs + 1));
  parent->subs[parent->nsubs++] = child;
}

static Bind *bind_new(const char *name) {
  Bind *b = pmalloc(sizeof(Bind));
  memset(b, 0, sizeof(Bind));
  b->name = pstrdup(name);
  return b;
}

static void bind_add_clause(Bind *b, Clause *c) {
  if (b->nclauses >= b->cap) {
    b->cap = b->cap ? b->cap * 2 : 4;
    b->clauses = prealloc(b->clauses, sizeof(Clause *) * b->cap);
  }
  b->clauses[b->nclauses++] = c;
}

static Clause *clause_new(Pattern **pats, int npats, Node *guard, Node *body) {
  Clause *c = pmalloc(sizeof(Clause));
  memset(c, 0, sizeof(Clause));
  c->pats = pats;
  c->npats = npats;
  c->guard = guard;
  c->body = body;
  c->line = body && body->line > 0 ? body->line : line_hint;
  return c;
}

static Node *parse_expr_mode(int cmd);
static Node *parse_expr(void);
static Node *parse_expr_cmd(void);
static Node *parse_statement(void);
static Node **parse_seq_until(const char *words, const char *puncts, int *count);
static Node *parse_dollar_pipe(int cmd);
static Node *parse_dollar(int cmd);
static Node *parse_body_and_where(int base_col);
static Bind *parse_def_bind(void);
static Bind *parse_raw_bind_single(void);
static Pattern *parse_pattern(void);
Node *seq_node(Node **items, int n);
static Node *transform_self(Node *e);

static int rs_no_in_flag = 0;
static int rs_let_depth = 0;

static int in_suppressed(void) {
  return rs_no_in_flag > 0;
}

static void push_no_in(void) { rs_no_in_flag++; }
static void pop_no_in(void) { rs_no_in_flag--; }
static void push_let(void) { rs_let_depth++; }
static void pop_let(void) { rs_let_depth--; }

static Token *peek(void) {
  if (cur_pos >= cur_tokens->len) return &cur_tokens->items[cur_tokens->len - 1];
  return &cur_tokens->items[cur_pos];
}

static Token *next_tok(void) {
  Token *t = peek();
  if (cur_pos < cur_tokens->len - 1) cur_pos++;
  return t;
}

static int at_eof(void) { return peek()->kind == TK_EOF; }
static int is_sep(Token *t) { return t->kind == TK_NEWLINE; }

static void skip_seps(void) {
  while (is_sep(peek())) next_tok();
}

static void skip_sep_comma(void) {
  while (is_sep(peek()) || (peek()->kind == TK_PUNCT && peek()->text && peek()->text[0] == ',')) next_tok();
}

static int tok_is_op(Token *t, const char *s) { return t->kind == TK_OP && t->text && strcmp(t->text, s) == 0; }
static int tok_is_ident(Token *t, const char *s) { return (t->kind == TK_IDENT || t->kind == TK_TYPE) && t->text && strcmp(t->text, s) == 0; }
static int tok_is_punct(Token *t, char c) { return t->kind == TK_PUNCT && t->text && t->text[0] == c; }

static int at_op(const char *s) { return tok_is_op(peek(), s); }
static int at_ident(const char *s) { return tok_is_ident(peek(), s); }
static int at_punct(char c) { return tok_is_punct(peek(), c); }

static int eat_op(const char *s) {
  if (!at_op(s)) return 0;
  next_tok();
  return 1;
}

static int eat_ident(const char *s) {
  if (!at_ident(s)) return 0;
  next_tok();
  return 1;
}

static int eat_punct(char c) {
  if (!at_punct(c)) return 0;
  next_tok();
  return 1;
}

static void expect_op(const char *s) {
  if (!eat_op(s)) {
    char msg[128];
    snprintf(msg, sizeof(msg), "expected '%s'", s);
    parser_fail_at(peek(), msg);
  }
}

static void expect_punct(char c) {
  if (!eat_punct(c)) {
    char msg[32];
    snprintf(msg, sizeof(msg), "expected '%c'", c);
    parser_fail_at(peek(), msg);
  }
}

static void expect_ident(const char *s) {
  if (!eat_ident(s)) {
    char msg[128];
    snprintf(msg, sizeof(msg), "expected '%s'", s);
    parser_fail_at(peek(), msg);
  }
}

static int ident_is_keyword(const char *s) {
  static const char *words[] = {
    "let", "in", "where", "if", "then", "else", "case", "of", "def", "end",
    "do", "while", "for", "unless", "begin", "return", "when", "rescue",
    "ensure", "elsif", "and", "or", "not", "try", "catch", "throw", "lazy",
    "force", "break", "next", "mut", "var", NULL
  };
  int i;
  for (i = 0; words[i]; i++) if (strcmp(s, words[i]) == 0) return 1;
  return 0;
}

static int ident_is_stop(const char *s) {
  static const char *words[] = {
    "then", "else", "end", "in", "of", "let", "do", "when", "rescue", "ensure", "elsif", NULL
  };
  int i;
  for (i = 0; words[i]; i++) if (strcmp(s, words[i]) == 0) return 1;
  return 0;
}

static int token_starts_word(Token *t, const char *words) {
  if (t->kind != TK_IDENT && t->kind != TK_TYPE) return 0;
  const char *p = words;
  const char *word_start;
  while (*p) {
    while (*p == '|') p++;
    word_start = p;
    while (*p && *p != '|') p++;
    size_t n = (size_t)(p - word_start);
    if (strlen(t->text) == n && strncmp(t->text, word_start, n) == 0) return 1;
  }
  return 0;
}

Node *seq_node(Node **items, int n) {
  int i;
  if (n == 0) return node_new(EX_EMPTY);
  if (n == 1) return items[0];
  Node *node = node_new(EX_SEQ);
  for (i = 0; i < n; i++) add_kid(node, items[i]);
  return node;
}

static Pattern *parse_pattern_primary(void);

static Pattern *parse_pattern(void) {
  Pattern *first = parse_pattern_primary();
  if (at_punct(':') && peek()->space_before == 0) {
    next_tok();
    Pattern *rest = parse_pattern();
    Pattern *cons = pat_new(PAT_CONS);
    pat_add(cons, first);
    pat_add(cons, rest);
    return cons;
  }
  if (at_punct(':')) {
    next_tok();
    Pattern *rest = parse_pattern();
    Pattern *cons = pat_new(PAT_CONS);
    pat_add(cons, first);
    pat_add(cons, rest);
    return cons;
  }
  return first;
}

static int can_start_pattern_token(Token *t) {
  if (t->kind == TK_INT || t->kind == TK_FLOAT || t->kind == TK_STR || t->kind == TK_SYM) return 1;
  if (t->kind == TK_PUNCT && (t->text[0] == '[' || t->text[0] == '(' || t->text[0] == '{')) return 1;
  if (tok_is_op(t, "-")) return 1;
  if (tok_is_op(t, "..")) return 1;
  if (tok_is_op(t, "...")) return 1;
  if (t->kind == TK_IDENT && !ident_is_keyword(t->text) && strcmp(t->text, "where") != 0) return 1;
  if (t->kind == TK_TYPE) return 1;
  return 0;
}

static Pattern *parse_pattern_primary(void) {
  Token *t = peek();
  if (tok_is_op(t, "-")) {
    next_tok();
    Token *n = next_tok();
    Pattern *p = pat_new(PAT_INT);
    if (n->kind == TK_INT) { p->kind = PAT_INT; p->ival = -n->ival; return p; }
    if (n->kind == TK_FLOAT) { p->kind = PAT_FLOAT; p->fval = -n->fval; return p; }
    parser_fail("expected number after '-' in pattern");
  }
  if (t->kind == TK_INT) { next_tok(); Pattern *p = pat_new(PAT_INT); p->ival = t->ival; return p; }
  if (t->kind == TK_FLOAT) { next_tok(); Pattern *p = pat_new(PAT_FLOAT); p->fval = t->fval; return p; }
  if (t->kind == TK_STR) {
    next_tok();
    Pattern *p = pat_new(PAT_STR);
    int i;
    for (i = 0; i < t->nparts; i++) {
      if (t->parts[i].interp) parser_fail("interpolation not allowed in pattern");
      char *joined = p->name ? NULL : NULL;
      (void)joined;
      if (!p->name) p->name = pstrdup(t->parts[i].text);
      else {
        size_t old = strlen(p->name);
        size_t add = strlen(t->parts[i].text);
        p->name = prealloc(p->name, old + add + 1);
        memcpy(p->name + old, t->parts[i].text, add + 1);
      }
    }
    if (!p->name) p->name = pstrdup("");
    return p;
  }
  if (t->kind == TK_SYM) { next_tok(); Pattern *p = pat_new(PAT_SYM); p->name = pstrdup(t->text); return p; }
  if (t->kind == TK_TYPE) { next_tok(); Pattern *p = pat_new(PAT_VAR); p->name = pstrdup(t->text); return p; }
  if (t->kind == TK_IDENT) {
    next_tok();
    if (strcmp(t->text, "_") == 0) return pat_new(PAT_WILD);
    if (strcmp(t->text, "true") == 0 || strcmp(t->text, "True") == 0) { Pattern *p = pat_new(PAT_BOOL); p->bval = 1; return p; }
    if (strcmp(t->text, "false") == 0 || strcmp(t->text, "False") == 0) { Pattern *p = pat_new(PAT_BOOL); p->bval = 0; return p; }
    if (strcmp(t->text, "nil") == 0 || strcmp(t->text, "null") == 0) return pat_new(PAT_NIL);
    if (ident_is_keyword(t->text)) parser_fail("unexpected keyword in pattern");
    Pattern *p = pat_new(PAT_VAR);
    p->name = pstrdup(t->text);
    return p;
  }
  if (tok_is_punct(t, '[')) {
    next_tok();
    skip_seps();
    Pattern *p = pat_new(PAT_LIST);
    if (eat_punct(']')) return p;
    for (;;) {
      Pattern *sub = parse_pattern();
      pat_add(p, sub);
      skip_seps();
      if (!eat_punct(',')) break;
      skip_seps();
    }
    expect_punct(']');
    return p;
  }
  if (tok_is_punct(t, '(')) {
    next_tok();
    skip_seps();
    Pattern *p = parse_pattern();
    skip_seps();
    expect_punct(')');
    return p;
  }
  if (tok_is_punct(t, '{')) {
    next_tok();
    skip_seps();
    Pattern *p = pat_new(PAT_RECORD);
    if (eat_punct('}')) return p;
    for (;;) {
      Token *key = next_tok();
      if (key->kind != TK_IDENT && key->kind != TK_TYPE) parser_fail("expected record field name");
      expect_punct(':');
      skip_seps();
      Pattern *sub = parse_pattern();
      p->fields = prealloc(p->fields, sizeof(char *) * (p->nfields + 1));
      p->fields[p->nfields] = pstrdup(key->text);
      p->nfields++;
      pat_add(p, sub);
      skip_seps();
      if (!eat_punct(',')) break;
      skip_seps();
    }
    expect_punct('}');
    return p;
  }
  if (tok_is_op(t, "..") || tok_is_op(t, "...")) {
    next_tok();
    Pattern *p = pat_new(PAT_REST);
    if (at_punct(']') || at_punct(')') || at_punct(',')) {
      pat_add(p, pat_new(PAT_WILD));
      return p;
    }
    pat_add(p, parse_pattern_primary());
    return p;
  }
  parser_fail("expected pattern");
  return NULL;
}

static int pattern_is_var_start(Token *t) { return can_start_pattern_token(t); }

static int parse_many_patterns(Pattern ***out, int *count) {
  Pattern **arr = NULL;
  int n = 0;
  for (;;) {
    Token *t = peek();
    if (is_sep(t) || t->kind == TK_EOF) break;
    if (tok_is_op(t, "=") || tok_is_op(t, "|") || tok_is_op(t, "->")) break;
    if (!pattern_is_var_start(t)) break;
    int saved = cur_pos;
    Token *before = peek();
    (void)saved; (void)before;
    Pattern *p = parse_pattern();
    arr = prealloc(arr, sizeof(Pattern *) * (n + 1));
    arr[n++] = p;
  }
  *out = arr;
  *count = n;
  return n;
}

static const char *ts_method_name = "";
static const char *ts_defining_class = "";
static int ts_has_parent = 0;
static char **ts_params = NULL;
static int ts_nparams = 0;

static void collect_pat_vars(Pattern *pat, char ***names, int *n) {
  int i;
  if (!pat) return;
  if (pat->kind == PAT_VAR && pat->name) {
    *names = prealloc(*names, sizeof(char *) * (*n + 1));
    (*names)[*n] = pat->name;
    (*n)++;
  }
  for (i = 0; i < pat->nsubs; i++) collect_pat_vars(pat->subs[i], names, n);
}

static char *super_method_name(void) {
  size_t dlen = strlen(ts_defining_class);
  size_t mlen = strlen(ts_method_name);
  char *name = pmalloc(dlen + mlen + 10);
  memcpy(name, "__super_", 8);
  memcpy(name + 8, ts_defining_class, dlen);
  name[8 + dlen] = '.';
  memcpy(name + 8 + dlen + 1, ts_method_name, mlen + 1);
  return name;
}

static Node *transform_self(Node *e) {
  if (!e) return NULL;
  int i;
  if (ts_has_parent && e->kind == EX_VAR && e->text && strcmp(e->text, "super") == 0) {
    Node *m = node_new(EX_METHOD);
    m->text = super_method_name();
    add_kid(m, node_text(EX_VAR, "self"));
    for (i = 0; i < ts_nparams; i++) add_kid(m, node_text(EX_VAR, ts_params[i]));
    return m;
  }
  if (ts_has_parent && e->kind == EX_CALL && e->nkids > 0 && e->kids[0]->kind == EX_VAR && e->kids[0]->text && strcmp(e->kids[0]->text, "super") == 0) {
    Node *m = node_new(EX_METHOD);
    m->text = super_method_name();
    add_kid(m, node_text(EX_VAR, "self"));
    for (i = 1; i < e->nkids; i++) add_kid(m, transform_self(e->kids[i]));
    return m;
  }
  if (e->kind == EX_VAR && e->text && e->text[0] == '@') {
    Node *recv = node_text(EX_VAR, "self");
    Node *m = node_new(EX_METHOD);
    {
      size_t flen = strlen(e->text + 1);
      m->text = pmalloc(flen + 9);
      memcpy(m->text, "__field_", 8);
      memcpy(m->text + 8, e->text + 1, flen + 1);
    }
    add_kid(m, recv);
    return m;
  }
  if (e->kind == EX_ASSIGN && e->text && e->text[0] == '@') {
    Node *recv = node_text(EX_VAR, "self");
    Node *m = node_new(EX_METHOD);
    {
      size_t flen = strlen(e->text + 1);
      m->text = pmalloc(flen + 12);
      memcpy(m->text, "__setfield_", 11);
      memcpy(m->text + 11, e->text + 1, flen + 1);
    }
    add_kid(m, recv);
    if (e->nkids > 0) add_kid(m, transform_self(e->kids[0]));
    return m;
  }
  if (e->kind == EX_GLOBALASSIGN && e->text && e->text[0] == '@') {
    Node *recv = node_text(EX_VAR, "self");
    Node *m = node_new(EX_METHOD);
    {
      size_t flen = strlen(e->text + 1);
      m->text = pmalloc(flen + 12);
      memcpy(m->text, "__setfield_", 11);
      memcpy(m->text + 11, e->text + 1, flen + 1);
    }
    add_kid(m, recv);
    if (e->nkids > 0) add_kid(m, transform_self(e->kids[0]));
    return m;
  }
  if (e->kind == EX_GLOBAL && e->text && e->text[0] == '@') {
    Node *recv = node_text(EX_VAR, "self");
    Node *m = node_new(EX_METHOD);
    {
      size_t flen = strlen(e->text + 1);
      m->text = pmalloc(flen + 9);
      memcpy(m->text, "__field_", 8);
      memcpy(m->text + 8, e->text + 1, flen + 1);
    }
    add_kid(m, recv);
    return m;
  }
  if (e->kind == EX_LAMBDA) {
    int saved_parent = ts_has_parent;
    ts_has_parent = 0;
    for (i = 0; i < e->nkids; i++) e->kids[i] = transform_self(e->kids[i]);
    ts_has_parent = saved_parent;
    return e;
  }
  for (i = 0; i < e->nkids; i++) e->kids[i] = transform_self(e->kids[i]);
  for (i = 0; i < e->nbinds; i++) {
    int j;
    for (j = 0; j < e->binds[i]->nclauses; j++) {
      if (e->binds[i]->clauses[j]->guard) e->binds[i]->clauses[j]->guard = transform_self(e->binds[i]->clauses[j]->guard);
      e->binds[i]->clauses[j]->body = transform_self(e->binds[i]->clauses[j]->body);
    }
  }
  for (i = 0; i < e->nalts; i++) {
    if (e->alts[i]->guard) e->alts[i]->guard = transform_self(e->alts[i]->guard);
    e->alts[i]->body = transform_self(e->alts[i]->body);
  }
  for (i = 0; i < e->ngens; i++) e->gens[i]->expr = transform_self(e->gens[i]->expr);
  return e;
}

static int seq_at_end(const char *words, const char *puncts) {
  Token *t = peek();
  if (t->kind == TK_EOF) return 1;
  {
    char pc = (t->kind == TK_PUNCT && t->text) ? t->text[0] : '\0';
    if (puncts && pc && strchr(puncts, pc)) return 1;
  }
  if (words) return token_starts_word(t, words);
  return 0;
}

static Node **parse_seq_until(const char *words, const char *puncts, int *count) {
  Node **items = NULL;
  int n = 0;
  for (;;) {
    skip_sep_comma();
    if (seq_at_end(words, puncts)) break;
    Node *stmt = parse_statement();
    items = prealloc(items, sizeof(Node *) * (n + 1));
    items[n++] = stmt;
  }
  *count = n;
  return items;
}

static Node *make_seq(Node **items, int n) { return seq_node(items, n); }

static int is_infix_op_name(const char *op) {
  static const char *ops[] = {"+", "-", "*", "/", "%", "++", "**", "==", "/=", "!=", "<", ">", "<=", ">=", "&&", "||", "|", "<->", NULL};
  int i;
  for (i = 0; ops[i]; i++) if (strcmp(op, ops[i]) == 0) return 1;
  return 0;
}

static int closer_token(Token *t) {
  if (t->kind == TK_EOF) return 1;
  if (t->kind == TK_IDENT || t->kind == TK_TYPE) {
    static const char *closers[] = {"end", "else", "in", "of", "then", "when", "rescue", "ensure", "catch", NULL};
    int i;
    for (i = 0; closers[i]; i++) if (strcmp(t->text, closers[i]) == 0) return 1;
  }
  if (t->kind == TK_PUNCT && strchr(")]}", t->text[0])) return 1;
  if (tok_is_op(t, "|")) return 1;
  return 0;
}

static Node *parse_body_seq(int base_col) {
  Node *first = parse_statement();
  Node *seq = node_new(EX_SEQ);
  add_kid(seq, first);
  for (;;) {
    int saved = cur_pos;
    Token *first_tok = peek();
    if (first_tok->kind == TK_NEWLINE && first_tok->semi) break;
    skip_seps();
    Token *t = peek();
    if (t->kind == TK_EOF || t->col <= base_col || closer_token(t)) {
      cur_pos = saved;
      break;
    }
    add_kid(seq, parse_statement());
  }
  if (seq->nkids == 1) return seq->kids[0];
  return seq;
}

static Bind **parse_where_binds(int where_col, int *count) {
  Bind **binds = NULL;
  int n = 0;
  for (;;) {
    skip_seps();
    Token *t = peek();
    if (t->kind == TK_EOF || t->col <= where_col || closer_token(t)) break;
    int saved_hint = line_hint;
    line_hint = t->line;
    Bind *b = parse_raw_bind_single();
    line_hint = saved_hint;
    binds = prealloc(binds, sizeof(Bind *) * (n + 1));
    binds[n++] = b;
  }
  *count = n;
  return binds;
}

static Node *apply_where(Node *body) {
  int saved = cur_pos;
  skip_seps();
  if (!at_ident("where")) { cur_pos = saved; return body; }
  Token *wt = next_tok();
  int nbinds = 0;
  Bind **binds = parse_where_binds(wt->col, &nbinds);
  Node *let_node = node_new(EX_LET);
  int i;
  for (i = 0; i < nbinds; i++) {
    let_node->binds = prealloc(let_node->binds, sizeof(Bind *) * (let_node->nbinds + 1));
    let_node->binds[let_node->nbinds++] = binds[i];
  }
  add_kid(let_node, body);
  return let_node;
}

static Node *parse_body_and_where(int base_col) {
  if (is_sep(peek())) {
    skip_seps();
    Node *body = parse_body_seq(base_col);
    return apply_where(body);
  }
  Node *body = parse_expr();
  return apply_where(body);
}

static Clause **parse_guard_clauses(int base_col, Pattern **pats, int npats, int *count) {
  Clause **clauses = NULL;
  int n = 0;
  for (;;) {
    int saved = cur_pos;
    skip_seps();
    if (!at_op("|")) { cur_pos = saved; break; }
    next_tok();
    skip_seps();
    Node *guard = parse_expr();
    if (!eat_op("=")) parser_fail("expected '=' after guard");
    skip_seps();
    Node *body = parse_body_and_where(base_col);
    clauses = prealloc(clauses, sizeof(Clause *) * (n + 1));
    clauses[n++] = clause_new(pats, npats, guard, body);
  }
  *count = n;
  return clauses;
}

static Clause *parse_clause_rest(Pattern **pats, int npats, int base_col) {
  Node *guard = NULL;
  if (at_op("|")) {
    next_tok();
    skip_seps();
    guard = parse_expr();
  }
  if (!eat_op("=")) parser_fail("expected '=' in definition");
  Node *body = parse_body_and_where(base_col);
  return clause_new(pats, npats, guard, body);
}

static int try_infix_def(const char *first_name, Bind **out) {
  Token *t = peek();
  if (t->kind != TK_OP || !is_infix_op_name(t->text)) return 0;
  if (cur_pos + 1 >= cur_tokens->len) return 0;
  Token *n = &cur_tokens->items[cur_pos + 1];
  if (n->kind != TK_IDENT || ident_is_keyword(n->text)) return 0;
  if (cur_pos + 2 >= cur_tokens->len) return 0;
  Token *after = &cur_tokens->items[cur_pos + 2];
  if (!tok_is_op(after, "=") && !tok_is_op(after, "|")) return 0;
  next_tok();
  next_tok();
  Pattern **pats = pmalloc(sizeof(Pattern *) * 2);
  Pattern *a = pat_new(PAT_VAR); a->name = pstrdup(first_name);
  Pattern *b = pat_new(PAT_VAR); b->name = pstrdup(n->text);
  pats[0] = a; pats[1] = b;
  Clause *c = parse_clause_rest(pats, 2, 1);
  Bind *bind = bind_new(t->text);
  bind_add_clause(bind, c);
  int extra = 0;
  Clause **more = parse_guard_clauses(1, pats, 2, &extra);
  int i;
  for (i = 0; i < extra; i++) bind_add_clause(bind, more[i]);
  *out = bind;
  return 1;
}

static Bind *parse_named_bind(int base_col) {
  Token *t = peek();
  if (tok_is_punct(t, '(')) {
    int saved = cur_pos;
    next_tok();
    Token *op = peek();
    if (op->kind == TK_OP && cur_pos + 1 < cur_tokens->len && tok_is_punct(&cur_tokens->items[cur_pos + 1], ')')) {
      next_tok();
      next_tok();
      Pattern **pats = NULL;
      int npats = 0;
      parse_many_patterns(&pats, &npats);
      Clause *c = parse_clause_rest(pats, npats, base_col);
      Bind *b = bind_new(op->text);
      bind_add_clause(b, c);
      return b;
    }
    cur_pos = saved;
    parser_fail("expected operator definition");
  }
  if (t->kind != TK_IDENT && t->kind != TK_TYPE) parser_fail("expected binding name");
  if (ident_is_keyword(t->text)) parser_fail("expected binding name");
  next_tok();
  Bind *infix_bind = NULL;
  if (try_infix_def(t->text, &infix_bind)) return infix_bind;
  Pattern **pats = NULL;
  int npats = 0;
  parse_many_patterns(&pats, &npats);
  int saved = cur_pos;
  skip_seps();
  if (at_op("|") && npats > 0) {
    int nclauses = 0;
    Clause **clauses = parse_guard_clauses(base_col, pats, npats, &nclauses);
    Bind *b = bind_new(t->text);
    int i;
    for (i = 0; i < nclauses; i++) bind_add_clause(b, clauses[i]);
    return b;
  }
  cur_pos = saved;
  Clause *c = parse_clause_rest(pats, npats, base_col);
  Bind *b = bind_new(t->text);
  bind_add_clause(b, c);
  int extra = 0;
  Clause **more = parse_guard_clauses(base_col, pats, npats, &extra);
  int i;
  for (i = 0; i < extra; i++) bind_add_clause(b, more[i]);
  return b;
}

static Bind *parse_raw_bind_single(void) {
  Token *t = peek();
  int base_col = t->col;
  return parse_named_bind(base_col);
}

static char *parse_def_name(void) {
  Token *t = peek();
  if (t->kind == TK_IDENT || t->kind == TK_TYPE) { next_tok(); return pstrdup(t->text); }
  if (t->kind == TK_OP) { next_tok(); return pstrdup(t->text); }
  if (tok_is_punct(t, '(')) {
    next_tok();
    Token *op = next_tok();
    if (op->kind != TK_OP) parser_fail("expected operator name");
    eat_punct(')');
    return pstrdup(op->text);
  }
  parser_fail("expected function name");
  return NULL;
}

static int parse_def_params(Pattern ***out, int *count) {
  *out = NULL;
  *count = 0;
  if (at_punct('(')) {
    next_tok();
    skip_seps();
    if (eat_punct(')')) return 1;
    Pattern **arr = NULL;
    int n = 0;
    for (;;) {
      Pattern *p = parse_pattern();
      arr = prealloc(arr, sizeof(Pattern *) * (n + 1));
      arr[n++] = p;
      if (eat_op("=")) { skip_seps(); (void)parse_expr(); }
      skip_seps();
      if (!eat_punct(',')) break;
      skip_seps();
    }
    expect_punct(')');
    *out = arr;
    *count = n;
    return 1;
  }
  int saved = cur_pos;
  Pattern **arr = NULL;
  int n = 0;
  parse_many_patterns(&arr, &n);
  Token *t = peek();
  if (n == 0 || is_sep(t) || t->kind == TK_EOF) {
    cur_pos = saved;
    return 0;
  }
  *out = arr;
  *count = n;
  return 1;
}

static Bind *parse_def_bind(void) {
  int saved_hint = line_hint;
  Token *def_tok = peek();
  line_hint = def_tok->line;
  expect_ident("def");
  char *name0 = parse_def_name();
  char *name = name0;
  if (at_op("=") && cur_pos + 1 < cur_tokens->len && tok_is_punct(&cur_tokens->items[cur_pos + 1], '(')) {
    next_tok();
    size_t len = strlen(name0);
    name = pmalloc(len + 2);
    memcpy(name, name0, len);
    name[len] = '=';
    name[len + 1] = '\0';
  }
  Pattern **pats = NULL;
  int npats = 0;
  parse_def_params(&pats, &npats);
  Bind *bind = bind_new(name);
  if (eat_op("=")) {
    Node *body = parse_body_and_where(def_tok->col);
    bind_add_clause(bind, clause_new(pats, npats, NULL, body));
    line_hint = saved_hint;
    return bind;
  }
  skip_seps();
  int nstmts = 0;
  Node **stmts = parse_seq_until("end", "", &nstmts);
  eat_ident("end");
  bind_add_clause(bind, clause_new(pats, npats, NULL, seq_node(stmts, nstmts)));
  line_hint = saved_hint;
  return bind;
}

static Node *make_dict_node(void) { return node_new(EX_DICT); }

static void dict_add(Node *dict, Node *key, Node *value) {
  add_kid(dict, key);
  add_kid(dict, value);
}

enum { MEMBER_DEF, MEMBER_ATTR, MEMBER_EMPTY };

typedef struct {
  int kind;
  Bind *bind;
  char **names;
  int nnames;
} ClassMember;

static void class_add_entry(Node *dict, const char *key, Node *value) {
  Node *k = node_new(EX_SYM);
  k->text = pstrdup(key);
  dict_add(dict, k, value);
}

static Node *lambda_wrap_self(Bind *method, const char *parent, const char *cname) {
  Clause *c = method->clauses[0];
  Node *body;
  int pi;
  int saved_hint = line_hint;
  ts_method_name = method->name;
  ts_defining_class = cname ? cname : "";
  ts_has_parent = parent != NULL;
  ts_params = NULL;
  ts_nparams = 0;
  for (pi = 0; pi < c->npats; pi++) collect_pat_vars(c->pats[pi], &ts_params, &ts_nparams);
  if (c->line > 0) line_hint = c->line;
  body = transform_self(c->body);
  line_hint = saved_hint;
  ts_has_parent = 0;
  ts_nparams = 0;
  Node *lam = node_new(EX_LAMBDA);
  lam->line = c->line;
  lam->pats = pmalloc(sizeof(Pattern *) * (c->npats + 1));
  Pattern *self_pat = pat_new(PAT_VAR);
  self_pat->name = pstrdup("self");
  lam->pats[0] = self_pat;
  int i;
  for (i = 0; i < c->npats; i++) lam->pats[i + 1] = c->pats[i];
  lam->npats = c->npats + 1;
  add_kid(lam, body);
  return lam;
}

static Bind *parse_class_decl(void) {
  int saved_hint = line_hint;
  line_hint = peek()->line;
  expect_ident("class");
  char *cname = parse_def_name();
  char *parent = NULL;
  if (eat_op("<")) parent = parse_def_name();
  skip_seps();
  Node *dict = make_dict_node();
  {
    Node *cls_flag = node_new(EX_BOOL);
    cls_flag->bval = 1;
    class_add_entry(dict, "__class", cls_flag);
  }
  Node *name_node = node_new(EX_STR);
  name_node->text = pstrdup(cname);
  class_add_entry(dict, "__name", name_node);
  if (parent) class_add_entry(dict, "__parent", node_text(EX_VAR, parent));
  for (;;) {
    skip_seps();
    if (at_ident("end") || at_eof()) break;
    if (at_ident("def")) {
      Bind *method = parse_def_bind();
      class_add_entry(dict, method->name, lambda_wrap_self(method, parent, cname));
      continue;
    }
    if (at_ident("attr")) {
      next_tok();
      for (;;) {
        Token *n = next_tok();
        if (n->kind != TK_SYM && n->kind != TK_GLOBAL && n->kind != TK_IDENT && n->kind != TK_TYPE)
          parser_fail("expected attribute name");
        const char *field = n->text + (n->text[0] == '@' ? 1 : 0);
        Node *get_lam = node_new(EX_LAMBDA);
        get_lam->line = n->line;
        Pattern *sp = pat_new(PAT_VAR); sp->name = pstrdup("self");
        get_lam->pats = pmalloc(sizeof(Pattern *));
        get_lam->pats[0] = sp;
        get_lam->npats = 1;
        Node *get_call = node_new(EX_METHOD);
        {
          size_t flen = strlen(field);
          get_call->text = pmalloc(flen + 9);
          memcpy(get_call->text, "__field_", 8);
          memcpy(get_call->text + 8, field, flen + 1);
        }
        add_kid(get_call, node_text(EX_VAR, "self"));
        add_kid(get_lam, get_call);
        class_add_entry(dict, field, get_lam);
        Node *set_lam = node_new(EX_LAMBDA);
        set_lam->line = n->line;
        Pattern *sp2 = pat_new(PAT_VAR); sp2->name = pstrdup("self");
        Pattern *vp = pat_new(PAT_VAR); vp->name = pstrdup("v");
        set_lam->pats = pmalloc(sizeof(Pattern *) * 2);
        set_lam->pats[0] = sp2;
        set_lam->pats[1] = vp;
        set_lam->npats = 2;
        Node *set_call = node_new(EX_METHOD);
        size_t flen = strlen(field);
        set_call->text = pmalloc(flen + 12);
        memcpy(set_call->text, "__setfield_", 11);
        memcpy(set_call->text + 11, field, flen + 1);
        add_kid(set_call, node_text(EX_VAR, "self"));
        add_kid(set_call, node_text(EX_VAR, "v"));
        add_kid(set_lam, set_call);
        char *setter_name = pmalloc(flen + 2);
        memcpy(setter_name, field, flen);
        setter_name[flen] = '=';
        setter_name[flen + 1] = '\0';
        class_add_entry(dict, setter_name, set_lam);
        if (!eat_punct(',')) break;
        skip_seps();
      }
      continue;
    }
    if (at_ident("pass")) { next_tok(); continue; }
    (void)parse_statement();
  }
  eat_ident("end");
  Bind *bind = bind_new(cname);
  Clause *only = clause_new(NULL, 0, NULL, dict);
  bind_add_clause(bind, only);
  line_hint = saved_hint;
  return bind;
}

static int is_assign_op_token(Token *t, char **op_out, int *plain_out) {
  if (tok_is_op(t, "=")) { *op_out = "="; *plain_out = 1; return 1; }
  if (tok_is_op(t, ":=")) { *op_out = ":="; *plain_out = 1; return 1; }
  if (tok_is_op(t, "+=")) { *op_out = "+"; *plain_out = 0; return 1; }
  if (tok_is_op(t, "-=")) { *op_out = "-"; *plain_out = 0; return 1; }
  if (tok_is_op(t, "*=")) { *op_out = "*"; *plain_out = 0; return 1; }
  if (tok_is_op(t, "%=")) { *op_out = "%"; *plain_out = 0; return 1; }
  if (tok_is_op(t, "/=")) { *op_out = "/"; *plain_out = 0; return 1; }
  return 0;
}

static Node *make_assign_node(Node *target, const char *op, int plain, Node *rhs) {
  if (target->kind == EX_VAR) {
    if (strcmp(op, ":=") == 0) {
      Node *n = node_new(EX_SET);
      n->text = pstrdup(target->text);
      add_kid(n, rhs);
      return n;
    }
    if (plain) {
      Node *n = node_new(EX_ASSIGN);
      n->text = pstrdup(target->text);
      add_kid(n, rhs);
      return n;
    }
    Node *n = node_new(EX_OPASSIGN);
    n->text = pstrdup(target->text);
    n->text2 = pstrdup(op);
    add_kid(n, rhs);
    return n;
  }
  if (target->kind == EX_GLOBAL) {
    Node *n = node_new(EX_GLOBALASSIGN);
    n->text = pstrdup(target->text);
    if (plain) add_kid(n, rhs);
    else {
      Node *infix = node_new(EX_INFIX);
      infix->text = pstrdup(op);
      add_kid(infix, node_text(EX_GLOBAL, target->text));
      add_kid(infix, rhs);
      add_kid(n, infix);
    }
    return n;
  }
  if (target->kind == EX_INDEX) {
    Node *n = node_new(EX_STOREINDEX);
    add_kid(n, target->kids[0]);
    add_kid(n, target->kids[1]);
    if (plain) add_kid(n, rhs);
    else {
      Node *infix = node_new(EX_INFIX);
      infix->text = pstrdup(op);
      Node *again = node_new(EX_INDEX);
      add_kid(again, target->kids[0]);
      add_kid(again, target->kids[1]);
      add_kid(infix, again);
      add_kid(infix, rhs);
      add_kid(n, infix);
    }
    return n;
  }
  if (target->kind == EX_METHOD && target->nkids == 1) {
    Node *call = node_new(EX_METHOD);
    size_t len = strlen(target->text);
    call->text = pmalloc(len + 2);
    memcpy(call->text, target->text, len);
    call->text[len] = '=';
    call->text[len + 1] = '\0';
    add_kid(call, target->kids[0]);
    if (plain) add_kid(call, rhs);
    else {
      Node *infix = node_new(EX_INFIX);
      infix->text = pstrdup(op);
      add_kid(infix, target);
      add_kid(infix, rhs);
      add_kid(call, infix);
    }
    return call;
  }
  parser_fail("bad assignment target");
  return NULL;
}

static Node *parse_postfix_expr(void);
static Node *parse_atom(void);
static int can_start_atom_token(Token *t, int seen_arg);
static Node *parse_block_expr(void);
static int looks_like_dict(void);
static int looks_like_label_dict(void);
static Node *parse_dict(void);
static Node *parse_record_update(void);
static Node *parse_lambda_expr(void);

static Node *parse_write_command(void) {
  Token *t = peek();
  Node *callee = NULL;
  if (t->kind == TK_GLOBAL && (strcmp(t->text, "$write") == 0 || strcmp(t->text, "$stdout") == 0)) {
    next_tok();
    callee = node_text(EX_GLOBAL, t->text);
  } else if (t->kind == TK_IDENT && (strcmp(t->text, "puts") == 0 || strcmp(t->text, "print") == 0 || strcmp(t->text, "write0") == 0)) {
    next_tok();
    callee = node_text(EX_VAR, t->text);
  } else {
    parser_fail("not a write command");
  }
  Token *n = peek();
  Node *call = node_new(EX_CALL);
  add_kid(call, callee);
  if (is_sep(n) || n->kind == TK_EOF || at_ident("end") || at_ident("else") || at_ident("if")) return call;
  for (;;) {
    add_kid(call, parse_expr());
    if (!eat_punct(',')) break;
    skip_seps();
  }
  return call;
}

static int is_write_command_start(Token *t) {
  if (t->kind == TK_GLOBAL) return strcmp(t->text, "$write") == 0 || strcmp(t->text, "$stdout") == 0;
  if (t->kind == TK_IDENT) return strcmp(t->text, "puts") == 0 || strcmp(t->text, "print") == 0 || strcmp(t->text, "write0") == 0;
  return 0;
}

static Node *parse_expr_statement(void) {
  Node *e;
  int saved = cur_pos;
  if (is_write_command_start(peek())) e = parse_write_command();
  else { cur_pos = saved; e = parse_expr_cmd(); }
  Token *t = peek();
  if (!is_sep(t) && t->kind != TK_EOF && t->space_before) {
    if (at_ident("if") || at_ident("unless") || at_ident("while")) {
      char *kw = pstrdup(t->text);
      next_tok();
      Node *cond = parse_expr();
      Node *wrap = node_new(EX_IF);
      if (strcmp(kw, "while") == 0) {
        Node *w = node_new(EX_WHILE);
        add_kid(w, cond);
        add_kid(w, e);
        return w;
      }
      if (strcmp(kw, "unless") == 0) {
        Node *not_node = node_new(EX_NOT);
        add_kid(not_node, cond);
        add_kid(wrap, not_node);
      } else add_kid(wrap, cond);
      add_kid(wrap, e);
      add_kid(wrap, node_new(EX_NIL));
      return wrap;
    }
  }
  return e;
}

static Node *parse_decl_statement(int is_mut) {
  next_tok();
  Token *name_tok = peek();
  if (name_tok->kind != TK_IDENT && name_tok->kind != TK_TYPE && name_tok->kind != TK_GLOBAL)
    parser_fail("expected variable name");
  next_tok();
  if (at_op("::")) {
    next_tok();
    int depth = 0;
    while (!at_eof()) {
      Token *x = peek();
      if (depth == 0 && (tok_is_op(x, "=") || is_sep(x))) break;
      if (x->kind == TK_PUNCT && strchr("([{", x->text[0])) depth++;
      if (x->kind == TK_PUNCT && strchr(")]}", x->text[0])) depth--;
      next_tok();
    }
  }
  Node *rhs;
  if (eat_op("=") || eat_op(":=")) {
    skip_seps();
    rhs = parse_expr_cmd();
  } else rhs = node_new(EX_NIL);
  Node *n = node_new(is_mut ? EX_VARMUT : EX_VARDECL);
  n->text = pstrdup(name_tok->text);
  add_kid(n, rhs);
  return n;
}

static Node *parse_target_postfix(void) {
  Token *t = peek();
  Node *node = NULL;
  if (t->kind == TK_GLOBAL) { next_tok(); node = node_text(EX_GLOBAL, t->text); }
  else if (t->kind == TK_IDENT || t->kind == TK_TYPE) { next_tok(); node = node_text(EX_VAR, t->text); }
  else return NULL;
  for (;;) {
    Token *x = peek();
    if (x->kind == TK_PUNCT && x->text[0] == '[' && !x->space_before) {
      next_tok();
      skip_seps();
      Node *idx = parse_expr();
      skip_seps();
      expect_punct(']');
      Node *n = node_new(EX_INDEX);
      add_kid(n, node); add_kid(n, idx);
      node = n;
      continue;
    }
    if (x->kind == TK_DOT && x->tight) {
      next_tok();
      Token *mt = peek();
      if (mt->kind != TK_IDENT && mt->kind != TK_TYPE && mt->kind != TK_OP) return node;
      next_tok();
      Node *m = node_new(EX_METHOD);
      m->text = pstrdup(mt->text);
      add_kid(m, node);
      node = m;
      continue;
    }
    break;
  }
  return node;
}

static Node *parse_statement_body(void);

static Node *parse_statement(void) {
  int saved_hint = line_hint;
  skip_seps();
  line_hint = peek()->line;
  Node *n = parse_statement_body();
  line_hint = saved_hint;
  return n;
}

static Node *parse_statement_body(void) {
  skip_seps();
  if (at_ident("def")) {
    Bind *b = parse_def_bind();
    Node *n = node_new(EX_BINDSTMT);
    n->binds = pmalloc(sizeof(Bind *));
    n->binds[0] = b;
    n->nbinds = 1;
    return n;
  }
  if (at_ident("var")) return parse_decl_statement(0);
  if (at_ident("mut")) return parse_decl_statement(1);
  if (at_punct('[')) {
    int saved = cur_pos;
    char *names[64];
    int nnames = 0;
    int is_dest = 0;
    next_tok();
    skip_seps();
    for (;;) {
      Token *t = peek();
      if (t->kind != TK_IDENT) break;
      names[nnames++] = pstrdup(t->text);
      next_tok();
      skip_seps();
      if (eat_punct(',')) { skip_seps(); continue; }
      break;
    }
    if (nnames > 0 && nnames < 64 && at_punct(']')) {
      next_tok();
      skip_seps();
      if (at_op("=")) {
        next_tok();
        skip_seps();
        is_dest = 1;
        {
          Node *rhs = parse_expr();
          Node *let_node = node_new(EX_LET);
          Bind *b = pmalloc(sizeof(Bind));
          Clause *cl = pmalloc(sizeof(Clause));
          Node **seq = pmalloc(sizeof(Node *) * (size_t)(nnames + 1));
          Node *tmpv = node_text(EX_VAR, "_dst");
          int i;
          memset(b, 0, sizeof(Bind));
          b->name = pstrdup("_dst");
          b->clauses = pmalloc(sizeof(Clause *));
          memset(cl, 0, sizeof(Clause));
          b->clauses[0] = cl;
          b->nclauses = 1;
          cl->body = rhs;
          cl->line = rhs && rhs->line > 0 ? rhs->line : line_hint;
          for (i = 0; i < nnames; i++) {
            Node *assign = node_new(EX_ASSIGN);
            Node *index = node_new(EX_INDEX);
            Node *num = node_new(EX_INT);
            num->ival = i;
            assign->text = names[i];
            add_kid(index, tmpv);
            add_kid(index, num);
            add_kid(assign, index);
            seq[i] = assign;
          }
          seq[nnames] = tmpv;
          let_node->binds = pmalloc(sizeof(Bind *));
          let_node->binds[0] = b;
          let_node->nbinds = 1;
          add_kid(let_node, seq_node(seq, nnames + 1));
          return let_node;
        }
      }
    }
    if (!is_dest) cur_pos = saved;
  }
  int saved = cur_pos;
  Token *start = peek();
  Node *target = NULL;
  int target_ok = 0;
  if (start->kind == TK_GLOBAL) {
    next_tok();
    target = node_text(EX_GLOBAL, start->text);
    target_ok = 1;
  } else if ((start->kind == TK_IDENT && !ident_is_keyword(start->text)) || start->kind == TK_TYPE) {
    Node *post = parse_target_postfix();
    if (post && (post->kind == EX_VAR || post->kind == EX_INDEX || (post->kind == EX_METHOD && post->nkids == 1))) {
      target = post;
      target_ok = 1;
    }
  }
  if (target_ok) {
    char *op = NULL;
    int plain = 0;
    if (is_assign_op_token(peek(), &op, &plain)) {
      next_tok();
      skip_seps();
      Node *rhs = parse_expr_cmd();
      return make_assign_node(target, op, plain, rhs);
    }
  }
  cur_pos = saved;
  return parse_expr_statement();
}

static Node *parse_return_expr(void) {
  expect_ident("return");
  Token *t = peek();
  if (is_sep(t) || t->kind == TK_EOF || tok_is_punct(t, '}') || tok_is_punct(t, ')') || tok_is_punct(t, ']') || at_ident("end") || at_ident("else"))
    return node1(EX_RETURN, node_new(EX_NIL));
  Node *n = node_new(EX_RETURN);
  add_kid(n, parse_expr());
  return n;
}

static Bind **parse_let_binds(int *nbinds_out, Pattern ***pat_pats, Node ***pat_exprs, int *npat_out) {
  Bind **binds = NULL;
  int n = 0;
  Pattern **ppats = NULL;
  Node **pexprs = NULL;
  int np = 0;
  for (;;) {
    skip_sep_comma();
    if (at_ident("in") || at_eof()) break;
    int saved = cur_pos;
    Token *t = peek();
    int saved_hint = line_hint;
    line_hint = t->line;
    int named = 0;
    if ((t->kind == TK_IDENT || t->kind == TK_TYPE) && !ident_is_keyword(t->text)) {
      int probe = cur_pos + 1;
      if (probe < cur_tokens->len) {
        Token *after = &cur_tokens->items[probe];
        if (tok_is_op(after, "=") || can_start_pattern_token(after) ||
            (after->kind == TK_OP && is_infix_op_name(after->text)) ||
            tok_is_punct(after, '('))
          named = 1;
      }
    }
    if (named) {
      push_no_in();
      {
        Bind *b = parse_named_bind(t->col);
        pop_no_in();
        binds = prealloc(binds, sizeof(Bind *) * (n + 1));
        binds[n++] = b;
      }
    } else {
      cur_pos = saved;
      Pattern *pat = parse_pattern();
      if (!eat_op("=")) parser_fail("expected '=' in let pattern binding");
      skip_seps();
      push_no_in();
      Node *e = parse_expr();
      pop_no_in();
      ppats = prealloc(ppats, sizeof(Pattern *) * (np + 1));
      pexprs = prealloc(pexprs, sizeof(Node *) * (np + 1));
      ppats[np] = pat;
      pexprs[np] = e;
      np++;
    }
    line_hint = saved_hint;
  }
  *nbinds_out = n;
  *pat_pats = ppats;
  *pat_exprs = pexprs;
  *npat_out = np;
  return binds;
}

static Node *wrap_pattern_bind(Pattern *pat, Node *value, Node *acc) {
  Clause *alt = clause_new(pmalloc(sizeof(Pattern *)), 1, NULL, acc);
  alt->pats[0] = pat;
  Node *n = node_new(EX_CASE);
  add_kid(n, value);
  n->alts = pmalloc(sizeof(Clause *));
  n->alts[0] = alt;
  n->nalts = 1;
  return n;
}

static Node *parse_let_expr_inner(void);

static Node *parse_let_expr(void) {
  Node *result;
  expect_ident("let");
  push_let();
  result = parse_let_expr_inner();
  pop_let();
  return result;
}

static Node *parse_let_expr_inner(void) {
  int nbinds = 0, npat = 0;
  Pattern **ppats = NULL;
  Node **pexprs = NULL;
  Bind **binds = parse_let_binds(&nbinds, &ppats, &pexprs, &npat);
  expect_ident("in");
  skip_seps();
  Node *body = parse_expr();
  int i;
  for (i = npat - 1; i >= 0; i--) body = wrap_pattern_bind(ppats[i], pexprs[i], body);
  if (nbinds == 0) return body;
  Node *let_node = node_new(EX_LET);
  let_node->binds = binds;
  let_node->nbinds = nbinds;
  add_kid(let_node, body);
  return let_node;
}

static Node *parse_lambda_expr(void) {
  expect_op("\\");
  Pattern **pats = NULL;
  int npats = 0;
  for (;;) {
    if (at_op("->")) break;
    Pattern *p = parse_pattern();
    pats = prealloc(pats, sizeof(Pattern *) * (npats + 1));
    pats[npats++] = p;
  }
  expect_op("->");
  skip_seps();
  Node *lam = node_new(EX_LAMBDA);
  lam->pats = pats;
  lam->npats = npats;
  add_kid(lam, parse_expr());
  return lam;
}

static Node *parse_loop_body(void) {
  int has_do = eat_ident("do");
  int has_then = has_do ? 0 : eat_ident("then");
  Token *t = peek();
  if (has_do || has_then || is_sep(t)) {
    skip_seps();
    int n = 0;
    Node **stmts = parse_seq_until("end", "", &n);
    eat_ident("end");
    return seq_node(stmts, n);
  }
  return parse_expr();
}

static Node *parse_if_expr(int invert) {
  if (invert) expect_ident("unless"); else expect_ident("if");
  Node *cond = parse_expr();
  if (invert) cond = node1(EX_NOT, cond);
  int saved = cur_pos;
  skip_seps();
  if (eat_ident("then")) {
    skip_seps();
    Node *th = parse_expr();
    int saved2 = cur_pos;
    skip_seps();
    Node *el_node;
    if (eat_ident("else")) {
      skip_seps();
      el_node = parse_expr();
    } else {
      cur_pos = saved2;
      el_node = node_new(EX_NIL);
    }
    Node *n = node_new(EX_IF);
    add_kid(n, cond); add_kid(n, th); add_kid(n, el_node);
    return n;
  }
  cur_pos = saved;
  Token *t = peek();
  if (!is_sep(t)) parser_fail("expected 'then'");
  skip_seps();
  int nth = 0;
  Node **th_stmts = parse_seq_until("else|end", "", &nth);
  Node *th = seq_node(th_stmts, nth);
  Node *el_node;
  if (eat_ident("else")) {
    skip_seps();
    int nel = 0;
    Node **el_stmts = parse_seq_until("end", "", &nel);
    el_node = seq_node(el_stmts, nel);
  } else el_node = node_new(EX_NIL);
  eat_ident("end");
  Node *n = node_new(EX_IF);
  add_kid(n, cond); add_kid(n, th); add_kid(n, el_node);
  return n;
}

static Clause *make_alt(Pattern *pat, Node *guard, Node *body) {
  Clause *c = pmalloc(sizeof(Clause));
  memset(c, 0, sizeof(Clause));
  c->pats = pmalloc(sizeof(Pattern *));
  c->pats[0] = pat;
  c->npats = 1;
  c->guard = guard;
  c->body = body;
  c->line = body && body->line > 0 ? body->line : line_hint;
  return c;
}

static Node *parse_case_expr(void) {
  expect_ident("case");
  Token *t = peek();
  int has_scrut = !(at_ident("of") || at_ident("when"));
  Node *scrut = has_scrut ? parse_expr() : node_new(EX_BOOL);
  if (has_scrut && scrut->kind == EX_BOOL) scrut->bval = 1;
  Node *n = node_new(EX_CASE);
  add_kid(n, scrut);
  if (eat_ident("of")) {
    skip_seps();
    Clause **alts = NULL;
    int nalts = 0;
    for (;;) {
      skip_seps();
      if (at_eof() || at_ident("end") || at_punct('}')) break;
      int saved_hint = line_hint;
      line_hint = peek()->line;
      Pattern *pat = parse_pattern();
      Node *guard = NULL;
      if (eat_op("|")) { skip_seps(); guard = parse_expr(); }
      else if (eat_ident("if")) guard = parse_expr();
      expect_op("->");
      skip_seps();
      Node *body = parse_expr();
      line_hint = saved_hint;
      alts = prealloc(alts, sizeof(Clause *) * (nalts + 1));
      alts[nalts++] = make_alt(pat, guard, body);
    }
    eat_ident("end");
    n->alts = alts;
    n->nalts = nalts;
    return n;
  }
  Clause **alts = NULL;
  int nalts = 0;
  for (;;) {
    skip_seps();
    if (at_ident("else")) {
      Token *et = peek();
      next_tok();
      int saved_hint = line_hint;
      line_hint = et->line;
      Token *bt = peek();
      Node *body;
      if (is_sep(bt)) {
        skip_seps();
        int nbody = 0;
        Node **stmts = parse_seq_until("end", "", &nbody);
        body = seq_node(stmts, nbody);
      } else body = parse_expr();
      line_hint = saved_hint;
      alts = prealloc(alts, sizeof(Clause *) * (nalts + 1));
      alts[nalts++] = make_alt(pat_new(PAT_WILD), NULL, body);
      break;
    }
    if (at_ident("end") || at_eof()) break;
    if (!at_ident("when")) parser_fail("expected 'when'");
    next_tok();
    skip_seps();
    int saved_hint = line_hint;
    line_hint = peek()->line;
    Pattern *pat = parse_pattern();
    Node *guard = NULL;
    if (eat_ident("if")) guard = parse_expr();
    eat_ident("then");
    Token *bt = peek();
    Node *body;
    if (is_sep(bt)) {
      skip_seps();
      int nbody = 0;
      Node **stmts = parse_seq_until("when|else|end", "", &nbody);
      body = seq_node(stmts, nbody);
    } else body = parse_expr();
    line_hint = saved_hint;
    alts = prealloc(alts, sizeof(Clause *) * (nalts + 1));
    alts[nalts++] = make_alt(pat, guard, body);
  }
  eat_ident("end");
  n->alts = alts;
  n->nalts = nalts;
  return n;
}

static Node *parse_try_like(const char *opener) {
  expect_ident(opener);
  skip_seps();
  int n = 0;
  Node **stmts = parse_seq_until("rescue|catch|end", "", &n);
  Node *body = seq_node(stmts, n);
  int has_handler = 0;
  if (eat_ident("rescue") || eat_ident("catch")) has_handler = 1;
  if (!has_handler) {
    eat_ident("end");
    return body;
  }
  skip_seps();
  char *var = pstrdup("err");
  Token *t = peek();
  if ((t->kind == TK_IDENT) && !ident_is_keyword(t->text)) {
    int saved = cur_pos;
    next_tok();
    Token *after = peek();
    if (is_sep(after) || after->kind == TK_EOF) var = pstrdup(t->text);
    else cur_pos = saved;
  }
  skip_seps();
  int nh = 0;
  Node **hstmts = parse_seq_until("end", "", &nh);
  eat_ident("end");
  Node *node = node_new(EX_TRY);
  node->text = var;
  add_kid(node, body);
  add_kid(node, seq_node(hstmts, nh));
  return node;
}

static Node *parse_expr_mode(int cmd) {
  if (at_ident("let")) return parse_let_expr();
  if (at_ident("if")) return parse_if_expr(0);
  if (at_ident("unless")) return parse_if_expr(1);
  if (at_ident("case")) return parse_case_expr();
  if (at_ident("while")) {
    expect_ident("while");
    Node *n = node_new(EX_WHILE);
    add_kid(n, parse_expr());
    add_kid(n, parse_loop_body());
    return n;
  }
  if (at_ident("for")) {
    expect_ident("for");
    skip_seps();
    Pattern *pat = parse_pattern();
    int ok = eat_op("<-");
    if (!ok) ok = eat_ident("in");
    if (!ok) parser_fail("expected 'in' or '<-' in for");
    skip_seps();
    Node *n = node_new(EX_FOR);
    Node *items_call = node_new(EX_CALL);
    Node *items_callee = node_text(EX_VAR, "items");
    add_kid(items_call, items_callee);
    add_kid(items_call, parse_expr());
    n->pats = pmalloc(sizeof(Pattern *));
    n->pats[0] = pat;
    n->npats = 1;
    add_kid(n, items_call);
    add_kid(n, parse_loop_body());
    return n;
  }
  if (at_ident("do")) {
    expect_ident("do");
    skip_seps();
    int nstmts = 0;
    Node **stmts = parse_seq_until("end", "", &nstmts);
    eat_ident("end");
    return seq_node(stmts, nstmts);
  }
  if (at_ident("begin")) return parse_try_like("begin");
  if (at_ident("try")) return parse_try_like("try");
  if (at_ident("return")) return parse_return_expr();
  if (at_ident("throw")) {
    expect_ident("throw");
    Token *t = peek();
    Node *n = node_new(EX_THROW);
    if (is_sep(t) || t->kind == TK_EOF) add_kid(n, node_new(EX_NIL));
    else add_kid(n, parse_expr());
    return n;
  }
  if (at_ident("lazy")) {
    expect_ident("lazy");
    Node *n = node_new(EX_LAZY);
    Token *t = peek();
    add_kid(n, (is_sep(t) || t->kind == TK_EOF) ? node_new(EX_NIL) : parse_expr_mode(0));
    return n;
  }
  if (at_ident("force")) {
    expect_ident("force");
    Node *n = node_new(EX_FORCE);
    Token *t = peek();
    add_kid(n, (is_sep(t) || t->kind == TK_EOF) ? node_new(EX_NIL) : parse_expr_mode(0));
    return n;
  }
  if (at_ident("break")) { next_tok(); return node_new(EX_BREAK); }
  if (at_ident("next")) { next_tok(); return node_new(EX_NEXT); }
  if (at_op("\\")) return parse_lambda_expr();
  return parse_dollar(cmd);
}

static Node *parse_expr(void) { return parse_expr_mode(0); }

static Node *parse_expr_cmd(void) { return parse_expr_mode(1); }

static Node *parse_dollar(int cmd);
static Node *parse_or(int cmd);
static Node *parse_and(int cmd);
static Node *parse_cmp(int cmd);
static Node *parse_range(int cmd);
static Node *parse_cons(int cmd);
static Node *parse_concat(int cmd);
static Node *parse_bitand(int cmd);
static Node *parse_add(int cmd);
static Node *parse_mul(int cmd);
static Node *parse_unary(int cmd);
static Node *parse_pow_expr(int cmd);
static Node *parse_app(int cmd);

static Node *parse_or(int cmd) {
  Node *l = parse_dollar_pipe(cmd);
  return l;
}

static Node *parse_dollar_pipe(int cmd) {
  Node *l = parse_and(cmd);
  for (;;) {
    if (eat_op("||")) {
      skip_seps();
      Node *r = parse_and(cmd);
      Node *n = node_new(EX_OR);
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    if (eat_op("|>")) {
      skip_seps();
      Node *r = parse_and(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = pstrdup("|>");
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    if (eat_op("?:")) {
      skip_seps();
      Node *r = parse_and(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = pstrdup("?:");
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_dollar(int cmd) {
  Node *l = parse_or(cmd);
  for (;;) {
    if (eat_op("$")) {
      skip_seps();
      Node *r = parse_dollar(0);
      Node *call = node_new(EX_CALL);
      add_kid(call, l);
      add_kid(call, r);
      l = call;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_and(int cmd) {
  Node *l = parse_cmp(cmd);
  while (eat_op("&&")) {
    skip_seps();
    Node *r = parse_cmp(cmd);
    Node *n = node_new(EX_AND);
    add_kid(n, l); add_kid(n, r);
    l = n;
  }
  return l;
}

static int is_cmp_op(const char *op) {
  static const char *ops[] = {"==", "/=", "!=", "<=", ">=", "<", ">", NULL};
  int i;
  for (i = 0; ops[i]; i++) if (strcmp(op, ops[i]) == 0) return 1;
  return 0;
}

static int is_backtick_op(const char *op) {
  size_t n = strlen(op);
  return n > 2 && op[0] == '`' && op[n - 1] == '`';
}

static Node *parse_cmp(int cmd) {
  Node *l = parse_range(cmd);
  for (;;) {
    Token *t = peek();
    if (t->kind == TK_OP && is_cmp_op(t->text)) {
      char *op = pstrdup(t->text);
      next_tok();
      skip_seps();
      Node *r = parse_range(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = op;
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    if (t->kind == TK_OP && is_backtick_op(t->text)) {
      size_t len = strlen(t->text);
      char *inner = pstrndup(t->text + 1, len - 2);
      next_tok();
      skip_seps();
      Node *r = parse_range(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = inner;
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    if (t->kind == TK_IDENT && strcmp(t->text, "in") == 0 && !in_suppressed()) {
      Node *m;
      next_tok();
      skip_seps();
      m = node_new(EX_METHOD);
      m->text = pstrdup("include?");
      add_kid(m, parse_range(cmd));
      add_kid(m, l);
      l = m;
      continue;
    }
    if (t->kind == TK_IDENT && strcmp(t->text, "not") == 0 && !in_suppressed()) {
      Token *after = (cur_pos + 1 < cur_tokens->len) ? &cur_tokens->items[cur_pos + 1] : peek();
      if (after->kind == TK_IDENT && strcmp(after->text, "in") == 0) {
        Node *m;
        Node *notn;
        next_tok();
        next_tok();
        skip_seps();
        m = node_new(EX_METHOD);
        m->text = pstrdup("include?");
        add_kid(m, parse_range(cmd));
        add_kid(m, l);
        notn = node1(EX_NOT, m);
        l = notn;
        continue;
      }
    }
    break;
  }
  return l;
}

static Node *parse_range(int cmd) {
  Node *l = parse_cons(cmd);
  if (eat_op("..")) {
    skip_seps();
    Node *r = parse_cons(cmd);
    Node *n = node_new(EX_RANGE);
    n->flag = 1;
    add_kid(n, l); add_kid(n, r);
    return n;
  }
  if (eat_op("...")) {
    skip_seps();
    Node *r = parse_cons(cmd);
    Node *n = node_new(EX_RANGE);
    n->flag = 0;
    add_kid(n, l); add_kid(n, r);
    return n;
  }
  return l;
}

static Node *parse_cons(int cmd) {
  Node *l = parse_concat(cmd);
  if (at_punct(':')) {
    next_tok();
    skip_seps();
    Node *r = parse_cons(cmd);
    Node *n = node_new(EX_INFIX);
    n->text = pstrdup(":");
    add_kid(n, l); add_kid(n, r);
    return n;
  }
  return l;
}

static Node *parse_bitand(int cmd) {
  Node *l = parse_add(cmd);
  for (;;) {
    Token *t = peek();
    if (t->kind == TK_OP && (strcmp(t->text, "&") == 0 || strcmp(t->text, "^") == 0 || strcmp(t->text, ">>") == 0)) {
      char *op = pstrdup(t->text);
      next_tok();
      skip_seps();
      Node *r = parse_add(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = op;
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_concat(int cmd) {
  Node *l = parse_bitand(cmd);
  for (;;) {
    if (eat_op("++") || eat_op("<<")) {
      skip_seps();
      Node *r = parse_bitand(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = pstrdup("++");
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_add(int cmd) {
  Node *l = parse_mul(cmd);
  for (;;) {
    if (at_op("+") || at_op("-")) {
      char *op = pstrdup(peek()->text);
      next_tok();
      skip_seps();
      Node *r = parse_mul(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = op;
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_mul(int cmd) {
  Node *l = parse_unary(cmd);
  for (;;) {
    if (at_op("*") || at_op("/") || at_op("%")) {
      char *op = pstrdup(peek()->text);
      next_tok();
      skip_seps();
      Node *r = parse_unary(cmd);
      Node *n = node_new(EX_INFIX);
      n->text = op;
      add_kid(n, l); add_kid(n, r);
      l = n;
      continue;
    }
    break;
  }
  return l;
}

static Node *parse_unary(int cmd) {
  if (at_ident("not")) {
    next_tok();
    Node *n = node_new(EX_NOT);
    add_kid(n, parse_unary(cmd));
    return n;
  }
  if (eat_op("-")) {
    Node *n = node_new(EX_NEG);
    add_kid(n, parse_unary(cmd));
    return n;
  }
  if (eat_op("!")) {
    Node *n = node_new(EX_NOT);
    add_kid(n, parse_unary(cmd));
    return n;
  }
  if (eat_op("+")) return parse_unary(cmd);
  if (eat_op("~")) {
    Node *call = node_new(EX_CALL);
    Node *callee = node_text(EX_VAR, "bnot");
    add_kid(call, callee);
    add_kid(call, parse_unary(cmd));
    return call;
  }
  return parse_pow_expr(cmd);
}

static Node *parse_pow_expr(int cmd) {
  Node *l = parse_app(cmd);
  if (eat_op("**")) {
    skip_seps();
    Node *r = parse_unary(cmd);
    Node *n = node_new(EX_INFIX);
    n->text = pstrdup("**");
    add_kid(n, l); add_kid(n, r);
    return n;
  }
  return l;
}

static Node *parse_dollar_pipe(int cmd);

static int can_start_app_arg(int seen_arg) {
  Token *t = peek();
  if (is_sep(t) || t->kind == TK_EOF) return 0;
  if (t->kind == TK_INT || t->kind == TK_FLOAT || t->kind == TK_STR || t->kind == TK_SYM || t->kind == TK_GLOBAL) return 1;
  if (t->kind == TK_PUNCT && strchr("([{", t->text[0])) return 1;
  if (tok_is_op(t, "-")) return 0;
  if (tok_is_op(t, "+")) return 0;
  if (tok_is_op(t, "!")) return 1;
  if (t->kind == TK_TYPE) return 1;
  if (t->kind == TK_IDENT) {
    if (ident_is_stop(t->text)) return 0;
    if (ident_is_keyword(t->text) && strcmp(t->text, "true") != 0 && strcmp(t->text, "false") != 0 &&
        strcmp(t->text, "nil") != 0 && strcmp(t->text, "True") != 0 && strcmp(t->text, "False") != 0)
      return 0;
    return 1;
  }
  return 0;
}

static int callable_form(Node *e) {
  return e->kind == EX_VAR || e->kind == EX_GLOBAL || e->kind == EX_METHOD;
}

static Node **parse_paren_args(int *count) {
  expect_punct('(');
  skip_seps();
  Node **args = NULL;
  int n = 0;
  if (eat_punct(')')) { *count = 0; return args; }
  for (;;) {
    Node *a = parse_expr();
    args = prealloc(args, sizeof(Node *) * (n + 1));
    args[n++] = a;
    skip_seps();
    if (!eat_punct(',')) break;
    skip_seps();
  }
  expect_punct(')');
  *count = n;
  return args;
}

static int token_is_block_start(void) {
  int saved = cur_pos;
  int result = 0;
  int depth = 0;
  int i;
  if (!at_punct('{')) return 0;
  next_tok();
  skip_seps();
  if (at_op("|")) result = 1;
  else {
    for (i = cur_pos; i < cur_tokens->len; i++) {
      Token *x = &cur_tokens->items[i];
      if (x->kind == TK_NEWLINE && depth == 0) break;
      if (x->kind == TK_PUNCT && strchr("([{", x->text[0])) { depth++; continue; }
      if (x->kind == TK_PUNCT && strchr(")]}", x->text[0])) {
        if (depth == 0) break;
        depth--;
        continue;
      }
      if (depth == 0 && tok_is_op(x, "->")) { result = 1; break; }
    }
  }
  cur_pos = saved;
  return result;
}

static int pf_no_trailing = 0;

static Node *with_trailing_block(Node *node) {
  if (!at_punct('{') || !token_is_block_start()) return node;
  if (pf_no_trailing && node->kind != EX_METHOD) return node;
  Node *block = parse_block_expr();
  if (node->kind == EX_METHOD || node->kind == EX_CALL) {
    add_kid(node, block);
    return node;
  }
  Node *call = node_new(EX_CALL);
  add_kid(call, node);
  add_kid(call, block);
  return call;
}

static Node *postfix_loop(Node *node) {
  for (;;) {
    Token *t = peek();
    if (t->kind == TK_PUNCT && t->text[0] == '[' && !t->space_before) {
      next_tok();
      skip_seps();
      {
        Node *idx = NULL;
        Node *lo = NULL;
        Node *hi = NULL;
        int is_slice = 0;
        skip_seps();
        if (at_op("..")) {
          next_tok();
          skip_seps();
          lo = node_new(EX_INT);
          lo->ival = 0;
          if (!at_punct(']')) hi = parse_expr();
          else { hi = node_new(EX_INT); hi->ival = -1; }
          is_slice = 1;
        } else {
          lo = parse_concat(0);
          skip_seps();
          if (at_op("..")) {
            next_tok();
            skip_seps();
            if (at_punct(']')) { hi = node_new(EX_INT); hi->ival = -1; }
            else hi = parse_expr();
            is_slice = 1;
          } else {
            idx = lo;
          }
        }
        skip_seps();
        expect_punct(']');
        if (is_slice) {
          Node *call = node_new(EX_CALL);
          Node *callee = node_text(EX_VAR, "slice");
          if (!lo) { lo = node_new(EX_INT); lo->ival = 0; }
          if (!hi) { hi = node_new(EX_INT); hi->ival = -1; }
          add_kid(call, callee);
          add_kid(call, node);
          add_kid(call, lo);
          add_kid(call, hi);
          node = call;
        } else {
          Node *n = node_new(EX_INDEX);
          add_kid(n, node); add_kid(n, idx);
          node = n;
        }
      }
      continue;
    }
    if (t->kind == TK_PUNCT && t->text[0] == '(' && !t->space_before) {
      int na = 0;
      Node **args = parse_paren_args(&na);
      Node *call = node_new(EX_CALL);
      add_kid(call, node);
      int i;
      for (i = 0; i < na; i++) add_kid(call, args[i]);
      node = call;
      continue;
    }
    if (t->kind == TK_DOT && t->tight) {
      next_tok();
      Token *mt = peek();
      char *name;
      if (mt->kind == TK_IDENT || mt->kind == TK_TYPE) { name = pstrdup(mt->text); next_tok(); }
      else if (mt->kind == TK_OP) { name = pstrdup(mt->text); next_tok(); }
      else parser_fail("expected method name");
      Node *method = node_new(EX_METHOD);
      method->text = name;
      add_kid(method, node);
      if (at_punct('(')) {
        int na = 0;
        Node **args = parse_paren_args(&na);
        int i;
        for (i = 0; i < na; i++) add_kid(method, args[i]);
      } else if (can_start_app_arg(0) && peek()->line == mt->line && !tok_is_punct(peek(), '{') &&
                 !(tok_is_punct(peek(), '[') && !peek()->space_before)) {
        for (;;) {
          add_kid(method, parse_postfix_expr());
          if (!eat_punct(',')) break;
          skip_seps();
        }
      }
      node = method;
      node = with_trailing_block(node);
      continue;
    }
    if (tok_is_punct(t, '{') && token_is_block_start()) {
      if (pf_no_trailing && node->kind != EX_METHOD) break;
      Node *block = parse_block_expr();
      if (node->kind == EX_METHOD) add_kid(node, block);
      else {
        Node *call = node_new(EX_CALL);
        add_kid(call, node);
        add_kid(call, block);
        node = call;
      }
      continue;
    }
    break;
  }
  return node;
}

static Node *parse_postfix_expr(void) {
  if (eat_op("-")) {
    Node *n = node_new(EX_NEG);
    add_kid(n, parse_postfix_expr());
    return n;
  }
  if (eat_op("!")) {
    Node *n = node_new(EX_NOT);
    add_kid(n, parse_postfix_expr());
    return n;
  }
  Node *atom = parse_atom();
  return postfix_loop(atom);
}

static Node *parse_app(int cmd) {
  Token *start = peek();
  int start_line = start->line;
  Node *f = parse_postfix_expr();
  Node **args = NULL;
  int nargs = 0;
  for (;;) {
    Token *t = peek();
    if (!can_start_app_arg(nargs > 0) || t->line != start_line) break;
    if (tok_is_punct(t, '(') && !t->space_before) {
      int na = 0;
      Node **pargs = parse_paren_args(&na);
      int i;
      for (i = 0; i < na; i++) {
        args = prealloc(args, sizeof(Node *) * (nargs + 1));
        args[nargs++] = pargs[i];
      }
      (void)cmd;
      continue;
    }
    {
      int saved_nb = pf_no_trailing;
      Node *arg;
      pf_no_trailing = 1;
      arg = parse_postfix_expr();
      pf_no_trailing = saved_nb;
      args = prealloc(args, sizeof(Node *) * (nargs + 1));
      args[nargs++] = arg;
    }
    if (cmd && callable_form(f) && eat_punct(',')) {
      skip_seps();
      int saved_nb2 = pf_no_trailing;
      Node *arg2;
      pf_no_trailing = 1;
      arg2 = parse_postfix_expr();
      pf_no_trailing = saved_nb2;
      args = prealloc(args, sizeof(Node *) * (nargs + 1));
      args[nargs++] = arg2;
    }
  }
  Node *node = f;
  if (nargs > 0) {
    node = node_new(EX_CALL);
    add_kid(node, f);
    int i;
    for (i = 0; i < nargs; i++) add_kid(node, args[i]);
  }
  return with_trailing_block(node);
}

static Node *parse_interp_source(const char *source) {
  TokenList *outer_tokens = cur_tokens;
  int saved_pos = cur_pos;
  const char *saved_source = cur_source;
  TokenList *inner = pmalloc(sizeof(TokenList));
  *inner = lex_source(source);
  cur_tokens = inner;
  cur_pos = 0;
  cur_source = lex_source_text();
  skip_seps();
  Node *e = parse_expr();
  skip_seps();
  cur_tokens = outer_tokens;
  cur_pos = saved_pos;
  cur_source = saved_source;
  return e;
}

static Node *string_node_from_token(Token *tok) {
  int all_lit = 1;
  int i;
  for (i = 0; i < tok->nparts; i++) if (tok->parts[i].interp) all_lit = 0;
  if (all_lit) {
    size_t total = 0;
    for (i = 0; i < tok->nparts; i++) total += strlen(tok->parts[i].text);
    char *joined = pmalloc(total + 1);
    joined[0] = '\0';
    for (i = 0; i < tok->nparts; i++) strcat(joined, tok->parts[i].text);
    Node *n = node_new(EX_STR);
    n->text = joined;
    return n;
  }
  Node *n = node_new(EX_INTERP);
  n->parts = tok->parts;
  n->nparts = tok->nparts;
  for (i = 0; i < tok->nparts; i++) {
    if (tok->parts[i].interp) add_kid(n, parse_interp_source(tok->parts[i].text));
  }
  return n;
}

static Node *parse_paren_atom(void) {
  expect_punct('(');
  skip_seps();
  Token *t = peek();
  if (t->kind == TK_OP) {
    int saved = cur_pos;
    next_tok();
    if (eat_punct(')')) return node_text(EX_VAR, t->text);
    cur_pos = saved;
  }
  if (eat_punct(')')) return node_new(EX_NIL);
  int n = 0;
  Node **stmts = parse_seq_until("", ")", &n);
  expect_punct(')');
  return seq_node(stmts, n);
}

static Gen *gen_new(int is_guard, Pattern *pat, Node *expr) {
  Gen *g = pmalloc(sizeof(Gen));
  memset(g, 0, sizeof(Gen));
  g->is_guard = is_guard;
  g->pat = pat;
  g->expr = expr;
  return g;
}

static Gen **parse_comp_gens(int *count) {
  Gen **gens = NULL;
  int n = 0;
  for (;;) {
    skip_seps();
    if (at_punct(']') || at_punct('}')) break;
    int saved = cur_pos;
    Gen *g = NULL;
    if (can_start_pattern_token(peek())) {
      int save2 = cur_pos;
      Pattern *pat = parse_pattern();
      if (eat_op("<-")) {
        Node *items_call;
        Node *items_callee;
        skip_seps();
        items_call = node_new(EX_CALL);
        items_callee = node_text(EX_VAR, "items");
        add_kid(items_call, items_callee);
        add_kid(items_call, parse_expr());
        g = gen_new(0, pat, items_call);
      } else {
        cur_pos = save2;
        (void)saved;
      }
    }
    if (!g) g = gen_new(1, NULL, parse_expr());
    gens = prealloc(gens, sizeof(Gen *) * (n + 1));
    gens[n++] = g;
    skip_seps();
    if (!eat_punct(',')) break;
    skip_seps();
  }
  *count = n;
  return gens;
}

static Node *parse_list_atom(void) {
  expect_punct('[');
  skip_seps();
  if (eat_punct(']')) return node_new(EX_LIST);
  Node *first = parse_expr();
  if (eat_op("|")) {
    skip_seps();
    int ngens = 0;
    Gen **gens = parse_comp_gens(&ngens);
    skip_seps();
    expect_punct(']');
    Node *n = node_new(EX_COMP);
    add_kid(n, first);
    n->gens = gens;
    n->ngens = ngens;
    return n;
  }
  Node *list = node_new(EX_LIST);
  add_kid(list, first);
  if (first->kind == EX_RANGE && at_punct(']')) {
    next_tok();
    return first;
  }
  for (;;) {
    skip_seps();
    if (!eat_punct(',')) break;
    skip_seps();
    if (at_punct(']')) break;
    add_kid(list, parse_expr());
  }
  skip_seps();
  expect_punct(']');
  return list;
}

static int looks_dict_comp(void) {
  int saved = cur_pos;
  int result = 0;
  int depth = 0;
  int i;
  for (i = saved + 1; i < cur_tokens->len; i++) {
    Token *t = &cur_tokens->items[i];
    if (t->kind == TK_PUNCT && strchr("([{", t->text[0])) depth++;
    else if (t->kind == TK_PUNCT && strchr(")]}", t->text[0])) {
      if (depth == 0) break;
      depth--;
    } else if (depth == 0 && tok_is_op(t, "=>")) {
      int j;
      for (j = i + 1; j < cur_tokens->len; j++) {
        Token *u = &cur_tokens->items[j];
        if (u->kind == TK_PUNCT && strchr("([{", u->text[0])) depth++;
        else if (u->kind == TK_PUNCT && strchr(")]}", u->text[0])) {
          if (depth == 0) break;
          depth--;
        } else if (depth == 0 && tok_is_op(u, "|")) { result = 1; break; }
        else if (depth == 0 && tok_is_punct(u, ',')) break;
      }
      break;
    } else if (depth == 0 && (tok_is_punct(t, ',') || t->kind == TK_NEWLINE)) break;
  }
  return result;
}

static Node *parse_dict_comp(void) {
  expect_punct('{');
  skip_seps();
  Node *k = parse_expr();
  expect_op("=>");
  skip_seps();
  Node *v = parse_expr();
  expect_op("|");
  skip_seps();
  int ngens = 0;
  Gen **gens = parse_comp_gens(&ngens);
  skip_seps();
  expect_punct('}');
  Node *pair = node_new(EX_LIST);
  add_kid(pair, k);
  add_kid(pair, v);
  Node *comp = node_new(EX_COMP);
  add_kid(comp, pair);
  comp->gens = gens;
  comp->ngens = ngens;
  Node *call = node_new(EX_CALL);
  add_kid(call, node_text(EX_VAR, "dict_from"));
  add_kid(call, comp);
  return call;
}

static Node *parse_record_update(void) {
  expect_punct('{');
  skip_seps();
  expect_op("..");
  Node *base = parse_postfix_expr();
  skip_seps();
  Node *acc = base;
  while (eat_punct(',')) {
    skip_seps();
    if (at_punct('}')) break;
    Token *kt = next_tok();
    if (kt->kind != TK_IDENT && kt->kind != TK_TYPE) parser_fail("expected field label in record update");
    expect_punct(':');
    skip_seps();
    Node *v = parse_expr();
    Node *upd = node_new(EX_UPDATE);
    upd->text = pstrdup(kt->text);
    add_kid(upd, acc);
    add_kid(upd, v);
    acc = upd;
    skip_seps();
  }
  skip_seps();
  expect_punct('}');
  return acc;
}

static Node *parse_dict(void) {
  expect_punct('{');
  skip_seps();
  Node *dict = node_new(EX_DICT);
  if (eat_punct('}')) return dict;
  for (;;) {
    skip_seps();
    if (at_punct('}')) break;
    Node *key;
    Node *value;
    int saved = cur_pos;
    Token *t0 = peek();
    Token *t1 = cur_pos + 1 < cur_tokens->len ? &cur_tokens->items[cur_pos + 1] : t0;
    if ((t0->kind == TK_IDENT || t0->kind == TK_TYPE || t0->kind == TK_STR) && tok_is_punct(t1, ':')) {
      next_tok();
      Node *k;
      if (t0->kind == TK_STR) {
        k = node_new(EX_STR);
        size_t total = 0;
        int i;
        for (i = 0; i < t0->nparts; i++) total += strlen(t0->parts[i].text);
        k->text = pmalloc(total + 1);
        k->text[0] = '\0';
        for (i = 0; i < t0->nparts; i++) strcat(k->text, t0->parts[i].text);
      } else {
        k = node_new(EX_SYM);
        k->text = pstrdup(t0->text);
      }
      (void)saved;
      expect_punct(':');
      skip_seps();
      value = parse_expr();
      key = k;
    } else {
      key = parse_expr();
      if (eat_op("=>")) { skip_seps(); value = parse_expr(); }
      else if (eat_punct(':')) { skip_seps(); value = parse_expr(); }
      else parser_fail("expected '=>' in dict entry");
    }
    add_kid(dict, key);
    add_kid(dict, value);
    skip_seps();
    if (!eat_punct(',')) break;
    skip_seps();
  }
  skip_seps();
  expect_punct('}');
  return dict;
}

static int looks_like_dict(void) {
  int saved = cur_pos;
  int result = 0;
  if (!at_punct('{')) return 0;
  int depth = 0;
  int i;
  for (i = saved + 1; i < cur_tokens->len; i++) {
    Token *t = &cur_tokens->items[i];
    if (t->kind == TK_PUNCT && strchr("([{", t->text[0])) { depth++; continue; }
    if (t->kind == TK_PUNCT && strchr(")]}", t->text[0])) {
      if (depth == 0) break;
      depth--;
      continue;
    }
    if (depth == 0 && tok_is_op(t, "=>")) { result = 1; break; }
    if (depth == 0 && tok_is_punct(t, ',')) break;
  }
  return result;
}

static int looks_like_label_dict(void) {
  if (cur_pos + 2 >= cur_tokens->len) return 0;
  Token *open = peek();
  Token *key = &cur_tokens->items[cur_pos + 1];
  Token *colon = &cur_tokens->items[cur_pos + 2];
  if (!tok_is_punct(open, '{')) return 0;
  return (key->kind == TK_IDENT || key->kind == TK_TYPE || key->kind == TK_STR) && tok_is_punct(colon, ':');
}

static Node *parse_block_expr(void) {
  if (looks_like_dict()) parser_fail("not a block");
  expect_punct('{');
  skip_seps();
  Pattern **pats = NULL;
  int npats = 0;
  if (eat_op("|")) {
    for (;;) {
      if (at_op("|")) break;
      Pattern *p = parse_pattern();
      pats = prealloc(pats, sizeof(Pattern *) * (npats + 1));
      pats[npats++] = p;
      if (!eat_punct(',')) break;
      skip_seps();
    }
    expect_op("|");
  } else {
    int saved = cur_pos;
    if (can_start_pattern_token(peek())) {
      Pattern *p = parse_pattern();
      if (eat_op("->")) {
        pats = pmalloc(sizeof(Pattern *));
        pats[0] = p;
        npats = 1;
      } else cur_pos = saved;
    }
  }
  int n = 0;
  Node **stmts = parse_seq_until("", "}", &n);
  expect_punct('}');
  Node *lam = node_new(EX_LAMBDA);
  lam->pats = pats;
  lam->npats = npats;
  add_kid(lam, seq_node(stmts, n));
  return lam;
}

static Node *parse_brace_atom(void) {
  Token *second = cur_pos + 1 < cur_tokens->len ? &cur_tokens->items[cur_pos + 1] : peek();
  if (second->kind == TK_PUNCT && second->text[0] == '}') {
    next_tok();
    next_tok();
    return make_dict_node();
  }
  if (tok_is_op(second, "..")) return parse_record_update();
  if (looks_dict_comp()) return parse_dict_comp();
  int saved = cur_pos;
  int is_dict = looks_like_dict();
  int is_label = looks_like_label_dict();
  cur_pos = saved;
  if (is_dict || is_label) return parse_dict();
  return parse_block_expr();
}

static Node *parse_atom(void) {
  Token *t = peek();
  if (t->kind == TK_INT) { next_tok(); Node *n = node_new(EX_INT); n->ival = t->ival; return n; }
  if (t->kind == TK_FLOAT) { next_tok(); Node *n = node_new(EX_FLOAT); n->fval = t->fval; return n; }
  if (t->kind == TK_STR) { next_tok(); return string_node_from_token(t); }
  if (t->kind == TK_SYM) { next_tok(); return node_text(EX_SYM, t->text); }
  if (t->kind == TK_GLOBAL) { next_tok(); return node_text(EX_GLOBAL, t->text); }
  if (tok_is_op(t, "\\")) return parse_lambda_expr();
  if (tok_is_punct(t, '(')) return parse_paren_atom();
  if (tok_is_punct(t, '[')) return parse_list_atom();
  if (tok_is_punct(t, '{')) return parse_brace_atom();
  if (t->kind == TK_TYPE) { next_tok(); return node_text(EX_VAR, t->text); }
  if (t->kind == TK_IDENT) {
    next_tok();
    if (strcmp(t->text, "true") == 0 || strcmp(t->text, "True") == 0) { Node *n = node_new(EX_BOOL); n->bval = 1; return n; }
    if (strcmp(t->text, "false") == 0 || strcmp(t->text, "False") == 0) { Node *n = node_new(EX_BOOL); n->bval = 0; return n; }
    if (strcmp(t->text, "nil") == 0 || strcmp(t->text, "null") == 0) return node_new(EX_NIL);
    if (strcmp(t->text, "otherwise") == 0) { Node *n = node_new(EX_BOOL); n->bval = 1; return n; }
    if (ident_is_keyword(t->text)) parser_fail("unexpected keyword");
    return node_text(EX_VAR, t->text);
  }
  parser_fail("expected expression");
  return NULL;
}

static int type_sig_ahead(void) {
  Token *t0 = peek();
  if (cur_pos + 1 >= cur_tokens->len) return 0;
  Token *t1 = &cur_tokens->items[cur_pos + 1];
  return (t0->kind == TK_IDENT || t0->kind == TK_TYPE) && tok_is_op(t1, "::");
}

static void skip_type_sig_line(void) {
  while (!at_eof() && !is_sep(peek())) next_tok();
  if (is_sep(peek())) next_tok();
}

static void skip_directive_line(void) {
  while (!at_eof() && !is_sep(peek())) next_tok();
  if (is_sep(peek())) next_tok();
}

static void prog_add(Program *prog, TopDecl *decl) {
  if (prog->len >= prog->cap) {
    prog->cap = prog->cap ? prog->cap * 2 : 16;
    prog->items = prealloc(prog->items, sizeof(TopDecl) * prog->cap);
  }
  prog->items[prog->len++] = *decl;
}

static int funcdef_lookahead(int after_name) {
  int depth = 0;
  int saw = 0;
  int i;
  for (i = after_name; i < cur_tokens->len; i++) {
    Token *t = &cur_tokens->items[i];
    if (t->kind == TK_EOF) return 0;
    if (depth == 0 && t->kind == TK_NEWLINE) {
      int j = i + 1;
      while (j < cur_tokens->len && cur_tokens->items[j].kind == TK_NEWLINE) j++;
      if (j >= cur_tokens->len) return 0;
      Token *u = &cur_tokens->items[j];
      if (tok_is_op(u, "|") || tok_is_op(u, "=")) { i = j - 1; continue; }
      return 0;
    }
    if (depth == 0 && (tok_is_op(t, "=") || tok_is_op(t, "|"))) return saw;
    if (t->kind == TK_PUNCT && strchr("([{", t->text[0])) depth++;
    else if (t->kind == TK_PUNCT && strchr(")]}", t->text[0])) {
      depth--;
      if (depth < 0) return 0;
    }
    saw = 1;
  }
  return 0;
}

static int try_top_func_def(Bind **out) {
  int saved = cur_pos;
  Token *t = peek();
  if (t->kind != TK_IDENT && t->kind != TK_TYPE) return 0;
  if (ident_is_keyword(t->text)) return 0;
  if (strcmp(t->text, "true") == 0 || strcmp(t->text, "false") == 0 || strcmp(t->text, "nil") == 0 ||
      strcmp(t->text, "True") == 0 || strcmp(t->text, "False") == 0) return 0;
  int saved_hint = line_hint;
  line_hint = t->line;
  int base_col = t->col;
  char *name = pstrdup(t->text);
  next_tok();
  Bind *infix_bind = NULL;
  if (try_infix_def(name, &infix_bind)) { *out = infix_bind; line_hint = saved_hint; return 1; }
  if (!funcdef_lookahead(saved + 1)) { cur_pos = saved; line_hint = saved_hint; return 0; }
  Pattern **pats = NULL;
  int npats = 0;
  parse_many_patterns(&pats, &npats);
  if (npats == 0) { cur_pos = saved; line_hint = saved_hint; return 0; }
  int saved2 = cur_pos;
  skip_seps();
  if (at_op("|")) {
    int nclauses = 0;
    Clause **clauses = parse_guard_clauses(base_col, pats, npats, &nclauses);
    Bind *b = bind_new(name);
    int i;
    for (i = 0; i < nclauses; i++) bind_add_clause(b, clauses[i]);
    *out = b;
    line_hint = saved_hint;
    return 1;
  }
  cur_pos = saved2;
  Clause *clause = parse_clause_rest(pats, npats, base_col);
  Bind *b = bind_new(name);
  bind_add_clause(b, clause);
  int extra = 0;
  Clause **more = parse_guard_clauses(base_col, pats, npats, &extra);
  int i;
  for (i = 0; i < extra; i++) bind_add_clause(b, more[i]);
  *out = b;
  line_hint = saved_hint;
  return 1;
}

static TopDecl parse_top_decl(void) {
  TopDecl decl;
  decl.unit = 0;
  memset(&decl, 0, sizeof(decl));
  for (;;) {
    skip_seps();
    if (type_sig_ahead()) { skip_type_sig_line(); continue; }
    if (at_ident("module") || at_ident("import")) { skip_directive_line(); continue; }
    break;
  }
  if (at_ident("def")) {
    decl.is_bind = 1;
    decl.bind = parse_def_bind();
    return decl;
  }
  if (at_ident("class")) {
    decl.is_bind = 1;
    decl.bind = parse_class_decl();
    return decl;
  }
  int saved = cur_pos;
  Bind *func = NULL;
  if (try_top_func_def(&func)) {
    decl.is_bind = 1;
    decl.bind = func;
    return decl;
  }
  cur_pos = saved;
  decl.is_bind = 0;
  decl.stmt = parse_statement();
  return decl;
}

Program parse_program(TokenList *tokens) {
  cur_tokens = tokens;
  cur_pos = 0;
  cur_source = lex_source_text();
  parser_unit_index++;
  if (parser_unit_source_count >= parser_unit_source_cap) {
    parser_unit_source_cap = parser_unit_source_cap ? parser_unit_source_cap * 2 : 16;
    parser_unit_sources = prealloc(parser_unit_sources, sizeof(char *) * (size_t)parser_unit_source_cap);
  }
  parser_unit_sources[parser_unit_source_count++] = cur_source;
  line_hint = 0;
  Program prog;
  memset(&prog, 0, sizeof(prog));
  skip_seps();
  while (!at_eof()) {
    TopDecl decl = parse_top_decl();
    prog_add(&prog, &decl);
    skip_seps();
  }
  return prog;
}
