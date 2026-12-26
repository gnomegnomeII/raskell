#ifndef RASKELL_H
#define RASKELL_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <ctype.h>
#include <math.h>

typedef enum {
  TK_EOF,
  TK_NEWLINE,
  TK_INT,
  TK_FLOAT,
  TK_STR,
  TK_IDENT,
  TK_GLOBAL,
  TK_TYPE,
  TK_OP,
  TK_SYM,
  TK_PUNCT,
  TK_DOT
} TokenKind;

typedef struct {
  int interp;
  char *text;
} StrPart;

typedef struct {
  TokenKind kind;
  char *text;
  int64_t ival;
  double fval;
  int line;
  int col;
  int space_before;
  int semi;
  int tight;
  StrPart *parts;
  int nparts;
} Token;

typedef struct {
  Token *items;
  int len;
  int cap;
} TokenList;

TokenList lex_source(const char *source);
void token_list_free(TokenList *list);

typedef enum {
  PAT_VAR,
  PAT_WILD,
  PAT_INT,
  PAT_FLOAT,
  PAT_STR,
  PAT_BOOL,
  PAT_SYM,
  PAT_NIL,
  PAT_LIST,
  PAT_CONS,
  PAT_REST,
  PAT_RECORD
} PatternKind;

typedef struct Pattern Pattern;
struct Pattern {
  PatternKind kind;
  char *name;
  int64_t ival;
  double fval;
  int bval;
  Pattern **subs;
  int nsubs;
  char **fields;
  int nfields;
};

typedef struct Node Node;

typedef enum {
  EX_INT,
  EX_FLOAT,
  EX_STR,
  EX_BOOL,
  EX_NIL,
  EX_SYM,
  EX_VAR,
  EX_GLOBAL,
  EX_LIST,
  EX_DICT,
  EX_RECORD,
  EX_RANGE,
  EX_INTERP,
  EX_LAMBDA,
  EX_CALL,
  EX_INFIX,
  EX_METHOD,
  EX_INDEX,
  EX_STOREINDEX,
  EX_IF,
  EX_CASE,
  EX_LET,
  EX_LETREC,
  EX_SEQ,
  EX_BINDSTMT,
  EX_ASSIGN,
  EX_GLOBALASSIGN,
  EX_OPASSIGN,
  EX_COMP,
  EX_WHILE,
  EX_FOR,
  EX_RETURN,
  EX_NEG,
  EX_NOT,
  EX_AND,
  EX_OR,
  EX_EMPTY,
  EX_VARDECL,
  EX_VARMUT,
  EX_SET,
  EX_REF,
  EX_DEREF,
  EX_RAW,
  EX_RAWBLOCK,
  EX_TYPEAS,
  EX_TRY,
  EX_THROW,
  EX_WITH,
  EX_FIELD,
  EX_UPDATE,
  EX_LAZY,
  EX_FORCE,
  EX_BREAK,
  EX_NEXT
} ExprKind;

typedef struct Clause Clause;
struct Clause {
  Pattern **pats;
  int npats;
  Node *guard;
  Node *body;
  int line;
};

typedef struct Bind Bind;
struct Bind {
  char *name;
  Clause **clauses;
  int nclauses;
  int cap;
};

typedef struct Gen Gen;
struct Gen {
  int is_guard;
  Pattern *pat;
  Node *expr;
};

struct Node {
  ExprKind kind;
  char *text;
  char *text2;
  int64_t ival;
  double fval;
  int bval;
  int flag;
  int line;
  int unit;
  Node **kids;
  int nkids;
  int capkids;
  Pattern **pats;
  int npats;
  Bind **binds;
  int nbinds;
  Gen **gens;
  int ngens;
  Clause **alts;
  int nalts;
  StrPart *parts;
  int nparts;
};

typedef struct {
  Bind *bind;
  Node *stmt;
  int is_bind;
  int unit;
} TopDecl;

typedef struct {
  TopDecl *items;
  int len;
  int cap;
} Program;

Program parse_program(TokenList *tokens);
Node *node_new(ExprKind kind);
void add_kid(Node *parent, Node *child);
Node *seq_node(Node **items, int n);
void parser_fail(const char *message);

typedef struct {
  char *name;
  char *signature;
} CompiledFunctionInfo;

char *generate_c(Program *program);
extern const char *raskell_runtime_source;

#endif
