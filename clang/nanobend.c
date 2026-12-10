// NanoBend
// ====
//
// The Linear Language: first-order functions over units, sums and pairs,
// where a function uses each value once, unless a λ of it says that its
// variable is erased (λ-x.) or shared (λ+x.). It is HVM5 with no sups, no
// dups and no lambda values. A function with no such λ copies and erases
// nothing.
//
// This file is the node's NanoBend: a Book that grows file by file, and a
// body, the one file that is not kept, run under a count of work (see
// Library, at the end). Each definition kept takes the Book's next number,
// and a later file names it by "@" and that number, where a name can
// stand: a type of another file is equal to itself only. One file at a
// time is the body: loaded, run and replaced, it takes no number. An
// error is a verdict, and a load that fails leaves the Book as it was,
// which can also go back to a mark (book_undo). A value may outlive the
// runs (val_keep), and no run writes a cell after its birth, so a run that
// fails is taken back by forgetting the cells it made (heap_back).
//
// Language
// ========
//
// File ::= (Alias | Def)*
//   Alias ::= Name "=" Type ";"           a type's name
//   Def   ::= Name ":" Type ("→" Type)?   a function's type, or a constant's,
//             "=" Fun ";"                 and its code
//
// Type ::=
//   Bot ::= "⊥"                  the empty type
//   Top ::= "⊤"                  the unit type
//   And ::= Type "&" Type        pairs; binds tighter than "|"
//   Sum ::= Type "|" Type        sums; both are right associative
//   Fix ::= "μ" Name "." Type    a fixed point, equal to its unrolling
//   Ref ::= Name | "(" Type ")"
//
// Fun ::=
//   Lam ::= "λ" Name "." Fun     names the next value
//   Era ::= "λ-" Name "." Fun    names it for no use: it is erased
//   Dup ::= "λ+" Name "." Fun    names it for any number of uses
//   Uni ::= "λ$" Fun             the next value is $
//   Get ::= "λ!" Fun             it is (a, b): a comes next, then b
//   Mat ::= "λ{" Arm Arm? "}"    it is -a or +a: a comes next, in that arm
//   Exp                          the body, once no value is left
//
// Arm ::= ("-:" | "+:") Fun ";"  the "-:" arm first; the last ";" may go
//
// Exp ::=
//   Var ::= Name                 a variable, or else a constant
//   One ::= "$"                  : ⊤
//   Inl ::= "-" x                : A | B, x : A
//   Inr ::= "+" x                : A | B, x : B
//   Tup ::= "(" x "," y ")"      : A & B; (x, y, z) is (x, (y, z)), (x) is x
//   Cal ::= Name "(" Exp ")"     f(x, y) calls f on a pair
//   Num ::= Dec | "0x" Hex       : U64; a number, in decimal or in hex
//   Opr ::= "[" x Op y "]"       : U64, x, y : U64; by "==" or "<", : ⊤ | ⊤
//
// Op ::= "+" | "-" | "*^" | "*" | "/" | "%" | "&" | "|" | "^" | "<<" | ">>"
//      | "==" | "<"
//
// Name ::= 1 or more of [a-zA-Z0-9_], the first not a digit
// Dec  ::= 1 or more of [0-9]
// Hex  ::= 1 or more of [0-9a-fA-F]
//
// Where the name of a type, a constant or a function can stand, "@" and a
// Dec stand for the definition of that number in the Book, which keeps
// those of the files loaded before.
//
// "//" starts a comment. A function `f : A → B` is a tree of λs, as in HVM5:
// its argument is the next value, each λ takes the next value, and what it
// finds inside comes next, before the values that were left. A constant
// `c : A` is a body alone, which stands for the constant where it is named:
// by a name alone, below its definition, so no constant is part of itself.
// A body's last definition is what its run enters. A value that goes to an
// arm its λ{} leaves out ends the run: it has no arm.
//
// The law
// -------
//
// On each path of a function, from its first λ to a body, the variable of
// a λx. occurs once in the body, that of a λ-x. never, and that of a λ+x.
// any number of times; a call's argument is part of the body. So a
// function with no mark is linear: it copies and erases no value.
//
// Numbers
// -------
//
// `U64` is a type's name that every file starts with, as if an alias
// defined above its first line, which a file's own alias of that name
// replaces: the numbers from 0 to 2^64 - 1. A number is written in
// decimal, or in hex after "0x"; one of 2^64 or more is refused. An
// operation is written in brackets, with its two operands: there is no
// precedence, and after the first operand comes the operator, so `[a - b]`
// is no injection. All arithmetic is unsigned, modulo 2^64, and total:
//
//   +  -  *    modulo 2^64            &  |  ^    bit by bit
//   *^         the high 64 bits of the product, which has 128
//   /  %       0 if y is 0            << >>      0 if y is 64 or more
//   == <       -$ if it does not hold, +$ if it does
//
// A comparison gives a sum: a function branches on a number by taking that
// sum with a λ{}. A number is a value like any other: named by λx., λ-x. or
// λ+x., under the law, and an operation uses up both its operands.
//
//
// Evaluation
// ==========
//
//   f(v)        (e the body that f's λs reach on v, naming w ..)
//   ----
//   e[x ← w ..]
//
// Calls are strict: an argument is a value before its function runs. A run
// counts its work, each language operation by its price (W_, below), and
// ends "out of work" past its limit (FUEL). Every cell is born of an
// operation that counts, and each call counts, by itself or by its
// function's λs: no run goes on without end and counts nothing.
//
// Each definition is compiled once, when its file loads, to code for a
// machine of slots: a call's frame is a window of the stack, whose slot 0
// is the argument, and the next ones the parts that the λs take out of it
// and the values that the body builds. The code is a list of instructions
// (Code, below), which one loop runs (Run). A λx. names a slot, and runs
// no instruction; a call that is its body's last reuses the frame, so a
// loop runs in constant stack. The Book keeps each file's code.
//
// A value is one word. A number is its 64 bits. Any other's ROW low bits
// are a chain of up to CHAIN signs, the outermost lowest, under a leading
// 1; the bits over them are the word, in the heap, of what they hold:
// nothing for "$", a pair's cell, a number's cell (a number under a sign is
// the first word of a cell), or a box's: the rest of a chain too long for
// one word. Types say which: no value has a tag, and matching a
// "-" or a "+" reads no memory.
//
// Cells
// -----
//
// A cell is two words: a pair's parts, a box's chain and a 0, or a number
// under a sign and a 0. A run's cell is HELD from the step that builds it
// until no live value reaches it: a λ! that takes its pair apart, a λ{}
// that takes its number or its chain out, or an erasure (a λ-x., and a
// λ+x. that a body uses not at all, at the body's start) lets it go, if no
// other value holds it. A λ+x. used n times holds n copies. So a run that
// builds as many pairs as it takes apart holds no more cells, and its
// cells are taken again (the free list): a cell let go is the next one
// built. A value whose cell may be held twice has MANY: its count says by
// how many. Only taking such a cell apart, and erasing, read a count.
//
// The most cells a run has held at once (its peak) says how far its cells
// spread: a read of a run's cell (a λ! of a pair, a number or a chain out
// of its cell) pays the rung of the peak (RUNGS), and a cell built past
// the peak pays W_PEAK. A kept cell's read pays KEPT_WORK; no run writes
// one.

#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <setjmp.h>
#include <signal.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

// macOS maps anonymous memory as one kernel object per 128 MB unless mmap's
// fd asks for 4 GB ones (HVM5's finding: ~800 objects cost more than a run).
#ifdef __APPLE__
#include <mach/vm_statistics.h>
#define MAP_FD VM_FLAGS_4GB_CHUNK
#else
#define MAP_FD -1
#endif

#define UNLIKELY(x) __builtin_expect(!!(x), 0)
#define LIKELY(x)   __builtin_expect(!!(x), 1)

// A function of the heap that its caller's loop takes in (Keep).
#define INRUN static inline __attribute__((always_inline))

// Types
// =====

typedef uint8_t  u8;
typedef uint32_t u32;
typedef int64_t  i64;
typedef unsigned long long u64;

typedef u64 Val;

// What each language operation counts (SPEC "Work"): an operation that the
// interpreter runs as one instruction counts 1, at least.
enum {
  W_STEP = 1, // a λ!; a pair or a number written; an operation; a row of
              // up to 16 signs put on a value that was not born with
              // them; a use of a shared value but its last; each cell that
              // an erasure lets go
  W_MAT  = 2, // a λ{}; a call that is its body's last
  W_CAL  = 3, // a call that is not its body's last, and its return
  W_ERA  = 4, // an erasure of a pair or a sum
  W_DIV  = 2, // a / or a %
  W_PEAK = 2, // a cell built past the run's peak of held cells
  W_DEEP = 1, // a unit of the stack's weight past the run's deepest
};
// A read of a run's cell, by the run's peak of held cells: up to each
// rung's cells, its price, more.
static const u64 RUNGS[][2] = {
  {(u64)1 << 13, 0},
  {(u64)1 << 16, 2},
  {(u64)1 << 19, 5},
  {(u64)1 << 22, 36},
  {(u64)1 << 40, 53},
};

// A type. NIL is no type: what a constant takes.
enum { NIL, BOT, TOP, U64, SUM, AND };

typedef struct {
  u8  tag;
  u32 a;
  u32 b;
} Type;

// A term, which starts at `at` in the source: an expression (x is a VAR's
// variable, an INJ's side, a CAL's function; a CAL of a constant has no
// argument, a = 0; a NUM's low half, b its high half; an OPR's operation,
// of a and b), or a λ over the tree a: LAM (x is its name, and b how
// often a body uses it: once, never (λ-x.) or ANY number of times (λ+x.)),
// UNI, GET, or MAT, over its "-:" arm a and its "+:" arm b (0: left out).
// Checked, it has its type: an expression's own, a λ's that of the value
// it takes.
enum { VAR, ONE, INJ, TUP, CAL, NUM, OPR, LAM, UNI, GET, MAT };

typedef struct {
  const char* at;
  u8          tag;
  u32         x;
  u32         a;
  u32         b;
  u32         type;
} Term;

// A name, and the variable in scope that has it: its number, from 1 (0:
// none); and its node of the names' tree (name_id).
typedef struct {
  const char* text;
  u32         size;
  u32         var;
  u32         bit;
  u32         way[2];
} Name;

// A variable in scope, the outermost first: its type, how often a body may
// use it (its λ's b), how often the body numbered `body` does (checked),
// and its slot.
typedef struct {
  u32 name;
  u32 type;
  u32 mark;
  u32 uses;
  u32 slot;
  u32 body;
} Var;

// A function or a constant (arg = NIL), under its name's id; its head
// (head_of); and its size, the terms of its tree (λs and expressions), its
// weight on the stack while a call of it waits. One of another file has
// no tree here: `book` is its number in the Book, and 1.
typedef struct {
  u32 arg;
  u32 ret;
  u32 tree;
  u32 book;
  u32 head;
  u32 size;
} Fun;

// A list of slots, or of types: one, over the rest; and how many they are.
typedef struct {
  u32 item;
  u32 rest;
  u32 size;
} List;

// Where a path's code stands: the slots of the values still to take, the
// next one first; the next free slot, over every slot that the path still
// reads; how many variables are named; and the work counted since the
// path's last pay.
typedef struct {
  u32 todo;
  u32 top;
  u32 vars;
  u32 itrs;
} Path;

// Code
// ----
//
// An instruction is 4 words: its operation, then 3 operands, slots of the
// frame (s, a, b, d, t) or numbers. The operation's word has, over its 8
// low bits, a chain w of signs with its leading 1, or a count n.
//   GET s b      s is (x, y): s becomes x, b becomes y; the cell is let go
//                (Cells); bit 8, 9 of the operation: x, y may have a cell
//   MAT s m p    s is -x or +x: becomes x; goes to m, or to p on "+".
//                Where m or p has bit 31, x is a number's cell, and becomes
//                the number; bit 30, x is a sum, and if no sign is left in
//                its word, becomes its box's chain; bit 29, the arm is a
//                MAT of s, bit 28 a GET of s, which run at once (ARM: the
//                bits under them)
//   CON d l h    d becomes the word of halves l and h
//   TUP d a b    d becomes (a, b), in a new cell, under the chain w
//   SGN d s n    d becomes s under the n signs of w (boxes if full)
//   NSG d s      d becomes the number s, in a new cell, under the chain w
//   CAL f d k    pays k; runs f on a frame that starts at d, with the n + 1
//                parts of its argument in its slots from 0 (n: its head's
//                pairs handed); the result comes back in d. With bit 12,
//                the slots of the parts follow, four a word: the frame's
//                slot i becomes the i-th. Bits 13 on: the caller's size
//   TCL f d k    pays k; with bit 12, slots 0 to n become the parts, whose
//                slots follow; goes to f
//   DUP s        s is held once more
//   ERA s t      s, of type t, is erased
//   RET s k      pays k; slot 0 becomes s; back to the caller
//   RTK w k      RET, of the word w
//   HLT l h n    an error: the function whose name is the n / 2 bytes at
//                the address of halves l and h has no arm for - (n even)
//                or + (n odd)
//   FIN          the run's end: its value is slot 0
//   ADD d a b    d becomes the number a + b: so each operation of OPRS
//                that gives a number; EQL: d becomes -$, or +$ if a == b;
//                so LTH. ADD_K: of a and the number b, which is under 2^32
// A function's code starts with a word that says its frame's slots, then
// its head, then two zeros (f, above, is where they are); then one GET for
// each pair of its head, which a call that hands the parts skips.
#define OPRS(X) \
  X(ADD, "+")   \
  X(SUB, "-")   \
  X(MLH, "*^")  \
  X(MUL, "*")   \
  X(DIV, "/")   \
  X(MOD, "%")   \
  X(AND, "&")   \
  X(IOR, "|")   \
  X(XOR, "^")   \
  X(SHL, "<<")  \
  X(SHR, ">>")  \
  X(EQL, "==")  \
  X(LTH, "<")

#define X(op, text) OP_##op,
#define K(op, text) OP_##op##_K,
enum {
  OP_GET, OP_MAT, OP_CON, OP_TUP, OP_SGN, OP_NSG, OP_CAL,
  OP_TCL, OP_DUP, OP_ERA, OP_RET, OP_RTK, OP_HLT, OP_FIN,
  OPRS(X)
  OP_END,
  OPRS(K)
};
#undef X
#undef K

// Globals
// =======

// A file is under FILE_MOST bytes: load_open refuses any other.
#define FILE_MOST ((u64)1 << 16)
// A load's C stack: more than the deepest file needs.
#define LOAD_STACK ((size_t)1 << 28)
// The heap's words: the kept cells' (Keep), then the runs', 16 GB.
#define HEAP_RUN  ((u64)1 << 41) // where the runs' cells start (Keep)
#define HEAP_SIZE (HEAP_RUN + ((u64)1 << 31))
// The code's words: the Book's from 0, the body's from BODY_AT; an arm's
// place is under ARM.
#define CODE_SIZE ((u64)1 << 28)
#define BODY_AT   (CODE_SIZE - ((u64)1 << 22))
#define ARM       ((u32)CODE_SIZE - 1)
// The most that the calls that wait may weigh (Fun's size), and the
// stack's slots: a frame has its function's size and one slot at most, so
// the stack holds those that wait, and one more, of 2^16 bytes of text.
// As many frames (a call's way back) as slots.
#define DEEP_MOST ((u64)1 << 26)
#define FLOW_SIZE (DEEP_MOST + ((u64)1 << 18))

// The most pairs of a function's head (head_of).
#define HEAD 15

// A name's text, as the two arguments of a "%.*s".
#define NAME(x) (int)NAMES[x].size, NAMES[x].text

// A row has ROW bits: CHAIN signs and their leading 1. The word of a cell
// is over them.
#define CHAIN 20
#define ROW   (CHAIN + 1)
#define FULL  ((u64)1 << CHAIN)
#define HIGH  (~(u64)0 << ROW)
#define UNIT  ((Val)1)
// A value whose cell others may hold (Cells).
#define MANY  ((Val)1 << 63)
// A run spends KEPT_WORK before it reads a kept cell (Keep), past the first
// read of its page.
#define KEPT_WORK 260
#define ANY   2

// Whether a value of type t may have a cell: a pair has, a sum may.
#define CELLS(t) (TYPES[t].tag >= SUM)

// What a load has at hand, and no more: all of it is zero when a load
// starts (load_open), so no load finds what another left.
static struct {
  // The file, where its text ends, and where its parser is.
  const char* src;
  const char* src_end;
  const char* p;
  // The file's own tables (temp: load_open). The names, and under each
  // name's id its alias, its function and where its code is; the terms;
  // of each type of the file, the one found equal to it. The variables in
  // scope, those of the function at hand from 0.
  void* temp;
  Name* names;
  u32   names_len;
  u32   names_max;
  u32*  alias;
  Fun*  funs;
  Term* terms;
  u32   terms_len;
  u32   terms_max;
  u32*  addr;
  u32*  same;
  Var*  vars;
  u32   vars_len;
  // The file's unit: its first type, how many types are its own (the
  // body's are the first room of TYPES, a kept file's all those from its
  // first on), the Book's length before it, and whether it is the body.
  u32   types_from;
  u32   types_own;
  u32   book_base;
  u32   loose;
  // The body at hand: its number; of the `once` variables in scope that a
  // body uses once, those it has not yet, and its uses too many (odd).
  u32   body;
  u32   once;
  u32   odd;
  // The calls of the file's own functions, to land once all is written:
  // a list of where each is in the code; the most slots a frame of the
  // function at hand has, and its size.
  u32   calls;
  u32   high;
  u32   size;
} L;
#define SRC       L.src
#define SRC_END   L.src_end
#define P         L.p
#define NAMES     L.names
#define NAMES_LEN L.names_len
#define NAMES_MAX L.names_max
#define ALIAS     L.alias
#define FUNS      L.funs
#define TERMS     L.terms
#define TERMS_LEN L.terms_len
#define TERMS_MAX L.terms_max
#define ADDR      L.addr
#define SAME      L.same
#define VARS      L.vars
#define VARS_LEN  L.vars_len
#define BOOK_BASE L.book_base
#define BODY      L.body
#define ONCE      L.once
#define ODD       L.odd

// What outlives a load: the types of the files kept, in the order they
// came, and the Book (below). The lists are a load's own. *_MAX is the
// entries a table has room for (tables).
static Type* TYPES;
static u32   TYPES_LEN = 1;
static u32   TYPES_MAX;
static u32   NUMS; // the type of the numbers, once the file has it
static List* LISTS;
static u32   LISTS_LEN = 1;
static u32   LISTS_MAX;
// The code: the Book's, up to BOOK_CODE, and the body's, from BODY_AT;
// HERE is where the next instruction goes, and FIN the run's end.
static u32*  CODE;
static u64   BOOK_CODE = 4;
static u64   HERE;
static u32*  FIN;

// The heap; the runs' cells' counts; the values that an erasure walks.
static Val* HEAP;
static u32* COUNT;
static Val* DEAD;
static Val* FLOW;
// The runs' cells: the next of the bump (the peak), the first let go (0:
// none, else the next let go is its first word), and the price of a read.
static u64  BUMP = HEAP_RUN;
static u64  GONE;
static u64  FUEL = ~(u64)0;

// The Book: an entry a definition kept, by its number: where its name
// stands in its file's text, which stays while it does; an alias's type,
// or else a function's two types (arg = NIL: a constant's) and its code.
typedef struct {
  const char* name;
  u32         size;
  u32         type;
  u32         arg;
  u32         ret;
  u32*        code;
} Def;
static Def* BOOK;
static u32  BOOK_LEN;
static u32  BOOK_MAX;

// Where an error jumps to, if a load is on (TRAPPED), and why.
static sigjmp_buf TRAP;
static int        TRAPPED;
static char       WHY[256];

#define X(op, text) text,
static const char* const OPR_TEXT[] = {OPRS(X)};
#undef X

// Prelude
// =======

// Says why, with the line of `at` if it is in the file at hand (NULL: no
// line). With a load or a run on, in WHY, and jumps to TRAP. With none, on
// stderr, and the process ends.
_Noreturn static void fail(const char* at, const char* fmt, ...) {
  u32 line = at && at >= SRC && at <= SRC_END;
  int n    = 0;
  for (const char* s = SRC; line && s < at; s++) {
    line += *s == '\n';
  }
  va_list ap;
  va_start(ap, fmt);
  if (!TRAPPED) {
    fflush(stdout);
    fprintf(stderr, line ? "nanobend:%u: " : "nanobend: ", line);
    vfprintf(stderr, fmt, ap);
    fprintf(stderr, "\n");
    exit(1);
  }
  if (line) {
    n = snprintf(WHY, sizeof WHY, "line %u: ", line);
  }
  vsnprintf(WHY + n, sizeof WHY - (size_t)n, fmt, ap);
  va_end(ap);
  siglongjmp(TRAP, 1);
}

// A limit of the machine, which is no verdict of a file or of a run, since
// another machine would not say it: the process says which, as nanobend's
// own word, and ends.
_Noreturn static void machine_die(const char* why) {
  TRAPPED = 0;
  fail(NULL, "%s", why);
}

// A table's next free index, if it has one.
static u32 next(u32* len, u32 max) {
  if (*len == max) {
    fail(P, "the program is too big");
  }
  return (*len)++;
}

// The table at *at, of *cap entries of `size` bytes, with room for n: it
// grows, to twice its entries at least, and gains no zeros: an entry is
// whole from where it is made. An index is 32 bits: no table has 2^32
// entries.
static void table(void* at, u32* cap, u64 n, size_t size) {
  void** t = at;
  if (n > *cap) {
    u64   more = n > 2 * (u64)*cap ? n : 2 * (u64)*cap;
    if (n >> 32) {
      fail(P, "the program is too big");
    }
    *cap = more >> 32 ? ~(u32)0 : (u32)more;
    *t   = realloc(*t, *cap * size);
    if (!*t) {
      machine_die("out of memory");
    }
  }
}

// Gives the tables room for `types` types and `defs` definitions; and the
// lists, which grow when they are full, for what a file of `bytes` bytes
// mostly brings: 4 a byte, past the empty list (no table is nowhere). No
// type and the empty list, which nothing makes, are written here.
static void tables(u64 types, u64 defs, u64 bytes) {
  table(&TYPES, &TYPES_MAX, types, sizeof *TYPES);
  table(&BOOK, &BOOK_MAX, defs, sizeof *BOOK);
  table(&LISTS, &LISTS_MAX, 1 + 4 * bytes, sizeof *LISTS);
  TYPES[0] = (Type){0};
  LISTS[0] = (List){0};
}

// Opens the load of the file `text`, if it is under FILE_MOST bytes:
// nothing is left of the load before (L); the file's own tables are taken,
// for a name, a term and a type a byte (and U64, main, the first of each),
// and a variable a byte; and the tables that stay
// get room for the file. Its own are not zeroed: an entry is whole from
// where it is made; the first name and the first term, none, from here.
static void load_open(const char* text) {
  u64 most = strlen(text);
  memset(&L, 0, sizeof L);
  if (most >= FILE_MOST) {
    fail(NULL, "the program is too big");
  }
  u64   vars = most + 1;
  char* at   = malloc((most + 3) * (sizeof *NAMES + sizeof *TERMS +
                                    sizeof *FUNS + sizeof *ALIAS +
                                    sizeof *ADDR + sizeof *SAME) +
                      vars * sizeof *VARS);
  if (!at) {
    machine_die("out of memory");
  }
  L.temp = at;
  NAMES  = (Name*)at;
  TERMS  = (Term*)(at += (most + 3) * sizeof *NAMES);
  FUNS   = (Fun*)(at += (most + 3) * sizeof *TERMS);
  VARS   = (Var*)(at += (most + 3) * sizeof *FUNS);
  ALIAS  = (u32*)(at += vars * sizeof *VARS);
  ADDR   = ALIAS + most + 3;
  SAME   = ADDR + most + 3;
  NAMES[0] = (Name){0};
  TERMS[0] = (Term){0};
  SRC          = text;
  SRC_END      = text + most;
  P            = text;
  NAMES_LEN    = 1;
  NAMES_MAX    = most + 3;
  TERMS_LEN    = 1;
  TERMS_MAX    = most + 1;
  LISTS_LEN    = 1;
  L.types_from = TYPES_LEN;
  L.types_own  = ~0u;
  BOOK_BASE    = BOOK_LEN;
  tables(TYPES_LEN + most + 2, BOOK_LEN + most, most);
}

// Ends the load: its own tables are freed, and nothing is at hand.
static void load_shut(void) {
  free(L.temp);
  memset(&L, 0, sizeof L);
}


// Val
// ===

// v less its outermost sign.
static inline Val val_peel(Val v) {
  return (v & HIGH) | ((v & ~HIGH) >> 1);
}

// Whether the sum v has no sign left in its word: then its cell is a box.
static inline int val_boxed(Val v) {
  return (v & ~HIGH) == UNIT;
}

// Whether v's row has room for n more signs.
static inline int val_room(Val v, u32 n) {
  return !((v & ~HIGH) >> (ROW - n));
}

// v under the n injections of w, which fit.
static inline Val val_wrap(Val v, u32 n, u32 w) {
  return (v & HIGH) | ((v & ~HIGH) << n) | w;
}

// The value of the cell at word `loc` of the heap, under no sign.
static inline Val val_cell(u64 loc) {
  return (Val)loc << ROW | UNIT;
}

// The number of v's cell in the heap (0: it has none).
static inline u64 val_loc(Val v) {
  return (v & ~MANY) >> ROW >> 1;
}

// The cell of the heap that v refers to.
static inline Val* val_at(Val v) {
  return HEAP + 2 * val_loc(v);
}

// The chain that the box v holds.
static inline Val val_rest(Val v) {
  return val_at(v)[0];
}

// Show
// ====

// Prints v of type t. FLOW holds what is left to print, the next on top:
// under its type, the second part of a pair whose first is being printed,
// and NIL, the end of a pair. U, the sum shown before T, guesses the next,
// looked up if wrong: a number's digits alternate two sums. A U64 is shown
// in decimal. The text goes in SHOW, as far as it has room.
static char* SHOW;
static u64   SHOW_LEN;
static u64   SHOW_MAX;

static void show_put(char c) {
  if (SHOW_LEN < SHOW_MAX) {
    SHOW[SHOW_LEN++] = c;
  }
}

static void val_show(Val v, u32 t) {
  Val*  sp = FLOW;
  Type* U  = TYPES;
  for (;;) {
    if (SHOW_LEN >= SHOW_MAX) {
      return;
    }
    Type* T = &TYPES[t];
    if (T->tag == SUM) {
      do {
        v = val_boxed(v) ? val_rest(v) : v;
        t = v & 1 ? T->b : T->a;
        show_put("-+"[v & 1]);
        v = val_peel(v);
        v = TYPES[t].tag == U64 ? val_at(v)[0] : v;
        Type* S = T;
        T = U;
        U = S;
      } while (t == T - TYPES);
      continue;
    }
    if (T->tag == AND) {
      Val* cell = val_at(v);
      show_put('(');
      *sp++ = NIL;
      *sp++ = cell[1];
      *sp++ = T->b;
      v = cell[0];
      t = T->a;
      continue;
    }
    if (T->tag == U64) {
      char digits[24];
      snprintf(digits, sizeof digits, "%llu", v);
      for (char* d = digits; *d; d++) {
        show_put(*d);
      }
    } else {
      show_put('$');
    }
    for (;;) {
      if (sp == FLOW) {
        return;
      }
      t = (u32)*--sp;
      if (t != NIL) {
        v = *--sp;
        show_put(',');
        break;
      }
      show_put(')');
    }
  }
}


// Parser
// ======

static void skip(void) {
  for (;;) {
    if (*P == ' ' || (u8)(*P - '\t') < 5) {
      P++;
    } else if (P[0] == '/' && P[1] == '/') {
      while (*P && *P != '\n') {
        P++;
      }
    } else {
      return;
    }
  }
}

// Whether s comes next: if so, skips it.
static inline u32 take(const char* s) {
  skip();
  u32 n = 0;
  while (s[n] && P[n] == s[n]) {
    n++;
  }
  P += s[n] ? 0 : n;
  return !s[n];
}

static void need(const char* s) {
  if (!take(s)) {
    fail(P, "expected %s", s);
  }
}

// Where the names' tree leads the name of n chars at s, by its bits under
// `end`: 8 a char, from 8 on, and zeros after.
static u32* name_way(const char* s, u32 n, u32 end) {
  u32* way = NAMES[0].way;
  u32  bit = 0;
  while (NAMES[*way].bit > bit && NAMES[*way].bit < end) {
    bit = NAMES[*way].bit;
    way = &NAMES[*way].way[bit / 8 <= n && s[bit / 8 - 1] >> bit % 8 & 1];
  }
  return way;
}

// The id of the name of n chars at s. A name's node has the first bit that
// told it from the name in its place, and the way on by each value of that
// bit: a way to no higher bit ends at the one name that may be the same.
// No bit is asked past the zeros after the chars, where every longer name
// differs: so the steps are a name's bits at most.
static u32 name_id(const char* s, u32 n) {
  Name* x = &NAMES[*name_way(s, n, 8 * n + 16)];
  u32   i = 0;
  while (i < n && i < x->size && s[i] == x->text[i]) {
    i++;
  }
  u32 a = i < n ? s[i] : 0;
  u32 b = i < x->size ? x->text[i] : 0;
  if (a == b) {
    return (u32)(x - NAMES);
  }
  u32  bit = 8 * i + 8 + (u32)__builtin_ctz(a ^ b);
  u32  own = a >> bit % 8 & 1;
  u32* way = name_way(s, n, bit);
  u32  y   = next(&NAMES_LEN, NAMES_MAX);
  NAMES[y] = (Name){s, n, 0, bit, {own ? *way : y, own ? y : *way}};
  ALIAS[y] = 0;
  FUNS[y]  = (Fun){0};
  *way     = y;
  return y;
}

// The id of the name that comes next.
static u32 name_parse(void) {
  skip();
  const char* s = P;
  while (isalnum((u8)*P) || *P == '_') {
    P++;
  }
  if (P == s || isdigit((u8)*s)) {
    fail(s, "expected a name");
  }
  return name_id(s, (u32)(P - s));
}

// The name of the Book's entry whose number comes next, after a "@": one
// that a file loaded before this one defined. It is a name of this file
// as any other, by its text, which has what the entry has: an alias, or a
// function with no tree here.
static u32 book_parse(void) {
  const char* at = P;
  if (!isdigit((u8)*P)) {
    fail(at, "expected a number of the Book");
  }
  errno = 0;
  u64 n = strtoull(P, (char**)&P, 10);
  if (errno || n >= BOOK_BASE) {
    fail(at, "the Book has no entry of that number");
  }
  u32 x = name_id(at - 1, (u32)(P - at) + 1);
  Def d = BOOK[n];
  ALIAS[x] = d.type;
  FUNS[x]  = (Fun){.arg  = d.arg,
                   .ret  = d.ret,
                   .book = d.type ? 0 : n + 1,
                   .head = d.type ? 0 : d.code[1]};
  return x;
}

static u32 type_new(u8 tag, u32 a, u32 b) {
  u32 t = next(&TYPES_LEN, TYPES_MAX);
  TYPES[t] = (Type){tag, a, b};
  // a load's type, found equal to none yet
  if (SAME) {
    SAME[t - L.types_from] = 0;
  }
  return t;
}

// The type of the numbers: one node, made when the file first names it, or
// first has an operation.
static u32 type_num(void) {
  NUMS = NUMS ?: type_new(U64, 0, 0);
  return NUMS;
}

static u32 type_parse(void);

// A fixed point is its body's own node, which the body reaches by its name:
// types are graphs, and unrolling one is free. U64 is a name that no file
// has to define.
static u32 type_parse_atom(void) {
  const char* at = P;
  u32 top = take("⊤");
  if (top || take("⊥")) {
    return type_new(top ? TOP : BOT, 0, 0);
  }
  if (take("(")) {
    u32 t = type_parse();
    need(")");
    return t;
  }
  if (take("μ")) {
    u32 x   = name_parse();
    u32 t   = type_new(NIL, 0, 0);
    u32 old = ALIAS[x];
    need(".");
    ALIAS[x] = t;
    TYPES[t] = TYPES[type_parse()];
    ALIAS[x] = old;
    if (TYPES[t].tag == NIL) {
      fail(at, "a fixed point of nothing");
    }
    return t;
  }
  u32 x = take("@") ? book_parse() : name_parse();
  if (!ALIAS[x] && x != name_id("U64", 3)) {
    fail(at, "unknown type %.*s", NAME(x));
  }
  return ALIAS[x] ?: type_num();
}

static u32 type_parse_and(void) {
  u32 a = type_parse_atom();
  return take("&") ? type_new(AND, a, type_parse_and()) : a;
}

static u32 type_parse(void) {
  u32 a = type_parse_and();
  return take("|") ? type_new(SUM, a, type_parse()) : a;
}

static u32 term_new(const char* at, u8 tag, u32 x, u32 a, u32 b) {
  u32 t = next(&TERMS_LEN, TERMS_MAX);
  TERMS[t] = (Term){at, tag, x, a, b, NIL};
  return t;
}

static u32 term_parse(void);

// What follows a "(": x ")" is x, and x "," .. ")" is the pair of x and the
// rest.
static u32 term_parse_tup(void) {
  u32 a = term_parse();
  if (take(")")) {
    return a;
  }
  need(",");
  return term_new(TERMS[a].at, TUP, 0, a, term_parse_tup());
}

// An expression: a name is a variable if one in scope has it, or else a
// function, before its argument, or a constant, whose tree is whole: one
// defined above. A digit starts a number, and a "[" an operation, whose
// operator is what comes after its first operand.
static u32 term_parse(void) {
  skip();
  const char* at = P;
  u32 x;
  switch (*P++) {
    case '$':
      return term_new(at, ONE, 0, 0, 0);
    case '[': {
      u32 a = term_parse();
      x = 0;
      while (x < OP_END - OP_ADD && !take(OPR_TEXT[x])) {
        x++;
      }
      if (x == OP_END - OP_ADD) {
        fail(P, "expected an operation");
      }
      u32 b = term_parse();
      need("]");
      return term_new(at, OPR, OP_ADD + x, a, b);
    }
    case '+':
    case '-':
      return term_new(at, INJ, *at == '+', term_parse(), 0);
    case '(':
      return term_parse_tup();
    case '@':
      x = book_parse();
      break;
    default:
      P--;
      if (isdigit((u8)*P)) {
        u32 hex = P[0] == '0' && P[1] == 'x';
        if (hex && !isxdigit((u8)P[2])) {
          fail(P, "expected a hex digit");
        }
        errno = 0;
        u64 n = strtoull(P, (char**)&P, hex ? 16 : 10);
        if (errno) {
          fail(at, "a number past 2^64");
        }
        return term_new(at, NUM, (u32)n, 0, (u32)(n >> 32));
      }
      x = name_parse();
  }
  if (NAMES[x].var) {
    return term_new(at, VAR, NAMES[x].var - 1, 0, 0);
  }
  if (take("(")) {
    return term_new(at, CAL, x, term_parse_tup(), 0);
  }
  if ((!FUNS[x].tree && !FUNS[x].book) || FUNS[x].arg) {
    fail(at, "%.*s is no variable, and no constant defined above", NAME(x));
  }
  return term_new(at, CAL, x, 0, 0);
}

static u32 tree_parse(void);

// The arm of a λ{} under `sign`, if it comes next: 0 if not.
static u32 arm_parse(const char* sign) {
  if (!take(sign)) {
    return 0;
  }
  u32 t = tree_parse();
  if (!take(";") && *P != '}') {
    fail(P, "expected ; or }");
  }
  return t;
}

// A function's tree: its λs, down to each body. A λx. has x in scope in
// the tree under it, for one use, or after a "-" none, or after a "+" any.
static u32 tree_parse(void) {
  skip();
  const char* at = P;
  if (!take("λ")) {
    return term_parse();
  }
  u32 n = 1;
  skip();
  switch (*P++) {
    case '!':
      return term_new(at, GET, 0, tree_parse(), 0);
    case '$':
      return term_new(at, UNI, 0, tree_parse(), 0);
    case '{': {
      u32 a = arm_parse("-:");
      u32 b = arm_parse("+:");
      need("}");
      if (!a && !b) {
        fail(at, "a λ{} with no arm");
      }
      return term_new(at, MAT, 0, a, b);
    }
    case '-':
      n = 0;
      break;
    case '+':
      n = ANY;
      break;
    default:
      P--;
  }
  u32 x = name_parse();
  if (NAMES[x].var) {
    fail(at, "%.*s is bound twice", NAME(x));
  }
  need(".");
  NAMES[x].var = ++VARS_LEN;
  u32 t = term_new(at, LAM, x, tree_parse(), n);
  NAMES[x].var = 0;
  VARS_LEN--;
  return t;
}

// Parses the file: the name of its last definition, or 0 if it has none.
static u32 file_parse(void) {
  u32 last = 0;
  while (skip(), *P) {
    const char* at = P;
    u32 x = name_parse();
    if (take("=")) {
      if (ALIAS[x]) {
        fail(at, "%.*s is defined twice", NAME(x));
      }
      ALIAS[x] = type_parse();
      need(";");
      if (!L.loose) {
        BOOK[next(&BOOK_LEN, BOOK_MAX)] =
            (Def){NAMES[x].text, NAMES[x].size, ALIAS[x], 0, 0, 0};
      }
      continue;
    }
    need(":");
    if (FUNS[x].ret) {
      fail(at, "%.*s is defined twice", NAME(x));
    }
    u32 a = type_parse();
    FUNS[x].arg = take("→") ? a : NIL;
    FUNS[x].ret = FUNS[x].arg ? type_parse() : a;
    need("=");
    u32 from     = TERMS_LEN;
    FUNS[x].tree = tree_parse();
    FUNS[x].size = TERMS_LEN - from;
    need(";");
    last         = x;
    if (!L.loose) {
      BOOK[next(&BOOK_LEN, BOOK_MAX)] = (Def){
          NAMES[x].text, NAMES[x].size, 0, FUNS[x].arg, FUNS[x].ret, 0};
    }
  }
  return last;
}

// Equality
// ========

// Whether the type t is of the file at hand: another file's is not, nor
// what the Book starts with.
static u32 type_own(u32 t) {
  return t >= L.types_from && t - L.types_from < L.types_own;
}

// The type that stands for t and for those found equal to it: a type of
// another file is alone.
static u32 type_root(u32 t) {
  u32* same = &SAME[t - L.types_from];
  return type_own(t) && *same ? *same = type_root(*same) : t;
}

// Whether types a and b are equal. Two of the file at hand are, each fixed
// point being its unrolling, unless a path down both meets two different
// formers: a pair met is one type from then on, equal if the pairs under
// it are, and if not, the check fails, which ends the load. A type of
// another file is equal to itself only; and ⊤, ⊥ and U64 to themselves,
// whoever wrote them.
static int type_equal(u32 a, u32 b) {
  a = type_root(a);
  b = type_root(b);
  if (a == b) {
    return 1;
  }
  Type A = TYPES[a];
  Type B = TYPES[b];
  if (A.tag != B.tag || (A.tag >= SUM && !(type_own(a) && type_own(b)))) {
    return 0;
  }
  if (A.tag < SUM) {
    return 1;
  }
  SAME[a - L.types_from] = b;
  return type_equal(A.a, B.a) && type_equal(A.b, B.b);
}

// Checker
// =======

static u32 list_new(u32 item, u32 rest) {
  table(&LISTS, &LISTS_MAX, (u64)LISTS_LEN + 1, sizeof *LISTS);
  LISTS[LISTS_LEN] = (List){item, rest, LISTS[rest].size + 1};
  return LISTS_LEN++;
}

// Checks that the expression t has type T, and counts each variable's use.
//
//   x : A ∈ Γ       ───────      a : A          b : B          a : A   b : B
//   ─────────       $ : ⊤     ──────────     ──────────     ────────────────
//   x : A                     -a : A | B     +b : A | B     (a, b) : A & B
//
//   f : A → B   a : A        c : A
//   ─────────────────        ─────
//   f(a) : B                 c : A
//
//                      a : U64   b : U64       a : U64   b : U64
//   ───────            ─────────────────       ─────────────────
//   n : U64            [a + b] : U64           [a < b] : ⊤ | ⊤
static void term_check(u32 t, u32 T) {
  Term* m    = &TERMS[t];
  Type  type = TYPES[T];
  m->type = T;
  switch (m->tag) {
    case VAR: {
      Var* v = &VARS[m->x];
      if (v->body != BODY) {
        v->body = BODY;
        v->uses = 0;
      }
      v->uses++;
      ODD    += v->mark != ANY && v->uses > v->mark;
      ODD    -= v->mark == 1 && v->uses == 1;
      if (!type_equal(v->type, T)) {
        fail(m->at, "%.*s has another type", NAME(v->name));
      }
      break;
    }
    case ONE: {
      if (type.tag != TOP) {
        fail(m->at, "$ where the type is not ⊤");
      }
      break;
    }
    case INJ: {
      if (type.tag != SUM) {
        fail(m->at, "%c where the type is not a sum", m->x ? '+' : '-');
      }
      term_check(m->a, m->x ? type.b : type.a);
      break;
    }
    case TUP: {
      if (type.tag != AND) {
        fail(m->at, "a pair where the type is not a pair");
      }
      term_check(m->a, type.a);
      term_check(m->b, type.b);
      break;
    }
    case CAL: {
      Fun* f = &FUNS[m->x];
      if (!f->ret) {
        fail(m->at, "%.*s is not defined", NAME(m->x));
      }
      if (m->a && !f->arg) {
        fail(m->at, "%.*s is a constant", NAME(m->x));
      }
      if (!type_equal(f->ret, T)) {
        fail(m->at, "%.*s gives another type", NAME(m->x));
      }
      if (m->a) {
        term_check(m->a, f->arg);
      }
      break;
    }
    case NUM: {
      if (type.tag != U64) {
        fail(m->at, "a number where the type is not U64");
      }
      break;
    }
    case OPR: {
      u8 a = TYPES[type.a].tag;
      u8 b = TYPES[type.b].tag;
      if (m->x < OP_EQL && type.tag != U64) {
        fail(m->at, "an operation where the type is not U64");
      }
      if (m->x >= OP_EQL && (type.tag != SUM || a != TOP || b != TOP)) {
        fail(m->at, "a comparison where the type is not ⊤ | ⊤");
      }
      term_check(m->a, type_num());
      term_check(m->b, type_num());
      break;
    }
  }
}

// Checks the tree t of f, n variables named so far: each λ against the
// next of the types in `todo`, those of the values still to take, where
// what it finds comes next; each body against f's result type, and against
// the law: it uses every variable as often as its λ says.
static void tree_check(u32 f, u32 t, u32 todo, u32 n) {
  if (!t) {
    return;
  }
  Term* m    = &TERMS[t];
  u32   T    = LISTS[todo].item;
  u32   rest = LISTS[todo].rest;
  Type  type = TYPES[T];
  if (m->tag < LAM) {
    if (todo) {
      fail(m->at, "a body with a value still to take");
    }
    BODY++;
    ODD  = ONCE;
    term_check(t, FUNS[f].ret);
    for (Var* v = VARS; ODD && v < VARS + n; v++) {
      u32 uses = v->body == BODY ? v->uses : 0;
      if (v->mark != ANY && uses != v->mark) {
        fail(m->at, "%.*s is used %u times", NAME(v->name), uses);
      }
    }
    return;
  }
  if (!todo) {
    fail(m->at, "a λ with no value to take");
  }
  m->type = T;
  switch (m->tag) {
    case LAM: {
      VARS[n] = (Var){m->x, T, m->b, 0, 0, 0};
      ONCE += m->b == 1;
      tree_check(f, m->a, rest, n + 1);
      ONCE -= m->b == 1;
      break;
    }
    case UNI: {
      if (type.tag != TOP) {
        fail(m->at, "λ$ where the type is not ⊤");
      }
      tree_check(f, m->a, rest, n);
      break;
    }
    case GET: {
      if (type.tag != AND) {
        fail(m->at, "λ! where the type is not a pair");
      }
      rest = list_new(type.b, rest);
      tree_check(f, m->a, list_new(type.a, rest), n);
      break;
    }
    case MAT: {
      if (type.tag != SUM) {
        fail(m->at, "λ{} where the type is not a sum");
      }
      tree_check(f, m->a, list_new(type.a, rest), n);
      tree_check(f, m->b, list_new(type.b, rest), n);
      break;
    }
  }
}

// Checks every definition.
static void file_check(void) {
  for (u32 x = 1; x < NAMES_LEN; x++) {
    Fun* f = &FUNS[x];
    if (f->ret) {
      tree_check(x, f->tree, f->arg ? list_new(f->arg, 0) : 0, 0);
    }
  }
}

// Evaluator
// =========

// Keep: what the node does with values outside the runs: what a cell is by
// its value's type, the values made and read by hand, and the values kept.
//
// An engine gives it these, on the heap between its runs:
static u64  hand_new(void);          // a cell that nothing holds
static Val  hand_box(Val v);         // v, a full chain, in a box
static void heap_back(void);         // forgets every cell of the runs' part,
                                     // and the compiled one's code

// A pair type that the node names (0: none): its first part is a number,
// and its second has the type that OPEN_TYPE says for that number. So a
// contract's state is kept by its main's type.
static u32 OPEN_PAIR;
static u32 (*OPEN_TYPE)(u64);

// The cell that the value v of type t is in (0: none), and in *k what that
// cell is: a pair's type; or, marked BOX, the sum's type whose chain goes
// on in it; or NIL, a number's under a sign.
#define BOX ((u32)1 << 31)
INRUN u64 val_in(Val v, u32 t, u32* k) {
  Type T = TYPES[t];
  if (T.tag < SUM || !val_loc(v)) {
    return 0;
  }
  while (T.tag == SUM && !val_boxed(v)) {
    t = v & 1 ? T.b : T.a;
    v = val_peel(v);
    T = TYPES[t];
  }
  *k = T.tag == SUM ? t | BOX : T.tag == AND ? t : NIL;
  return val_loc(v);
}

// The type of word i of the cell at `cell`, which is k (val_in), if that
// word is a value's (NIL: it is a number, or the 0 of a box or a number).
INRUN u32 word_type(u32 k, Val* cell, u32 i) {
  u32 t = k & BOX ? (i ? NIL : k & ~BOX)
          : !k ? NIL
          : !i ? TYPES[k].a
          : k == OPEN_PAIR ? OPEN_TYPE(cell[0]) : TYPES[k].b;
  return TYPES[t].tag == U64 ? NIL : t;
}

#include "keep.c"


// What keep.c asks of an engine, on the heap between the runs: a cell
// made by hand is taken as a run's is, and is held (Cells); heap_back
// forgets them all. A box's second word is 0.
static u64 hand_new(void) {
  u64 w = GONE;
  if (w) {
    GONE = HEAP[w];
    return w;
  }
  BUMP += 2;
  return BUMP - 2;
}

static Val hand_box(Val v) {
  return val_pair(v, 0);
}

// The next run holds no cell, and has held none.
static void heap_back(void) {
  BUMP = HEAP_RUN;
  GONE = 0;
}

// v, held once more: a run's cell's count rises.
static inline Val val_share(Val v) {
  u64 w = (v & ~MANY) >> ROW;
  if (w < HEAP_RUN) {
    return v;
  }
  u32* c = &COUNT[(w - HEAP_RUN) / 2];
  *c = v & MANY ? *c + 1 : 2;
  return v | MANY;
}

// Compiler
// ========

// Writes an instruction where the code ends: a load's code is under its
// room's end.
static u64 code_put(u32 op, u32 a, u32 b, u32 c) {
  u32* i = CODE + HERE;
  if (HERE + 4 > (L.loose ? CODE_SIZE : BODY_AT)) {
    machine_die("out of memory");
  }
  i[0]  = op;
  i[1]  = a;
  i[2]  = b;
  i[3]  = c;
  HERE += 4;
  return HERE - 4;
}

// The path's next slot.
static u32 slot_new(Path* p) {
  L.high = ++p->top > L.high ? p->top : L.high;
  return p->top - 1;
}

// The head of a function whose tree is t: how many pairs its first λs take
// apart along its argument's spine: a λ!, then, while a λ that takes a
// whole value takes the first part, the λ! of the second: λ! λa. λ! λb. c
// has two, and λ! λ{..} one. A call whose argument writes that many pairs
// on its spine hands their parts: the pairs take no cell.
static u32 head_of(u32 t) {
  u32 n = 0;
  for (; TERMS[t].tag == GET && n < HEAD; t = TERMS[TERMS[t].a].a) {
    n++;
    if (TERMS[TERMS[t].a].tag < LAM || TERMS[TERMS[t].a].tag > UNI) {
      break;
    }
  }
  return n;
}

static void term_into(u32 t, Path* p);

// Counts each variable's uses in the expression t.
static void term_count(u32 t) {
  Term* m = &TERMS[t];
  if (m->tag == VAR) {
    VARS[m->x].uses++;
  }
  if ((m->tag == INJ || m->tag == TUP || m->tag == OPR || m->tag == CAL) &&
      m->a) {
    term_count(m->a);
  }
  if (m->tag == TUP || m->tag == OPR) {
    term_count(m->b);
  }
}

// The slot of variable x at a use: a shared one's value is held once more
// for each use but its last.
static u32 var_use(u32 x, Path* p) {
  Var* v = &VARS[x];
  if (v->mark == ANY && CELLS(v->type) && --v->uses) {
    p->itrs += W_STEP;
    code_put(OP_DUP, v->slot, 0, 0);
  }
  return v->slot;
}

// The slot of t's value: a variable's own, if no sign is put over it; any
// other value goes in the path's next slot.
static u32 term_emit(u32 t, Path* p) {
  if (TERMS[t].tag == VAR) {
    return var_use(TERMS[t].x, p);
  }
  u32 d = p->top;
  term_into(t, p);
  return d;
}

// Emits the call m, its argument from the path's next slot d on: the parts
// of the pairs of its function's head, if the argument writes them all, in
// the slots from d, and after them the rest; else the whole argument, in
// d. A `last` call moves them to its frame's slot 0 on; any other runs on
// a frame that starts at d, and its result comes back in d. A function of
// another file is called by its code in the Book; one of the file at hand,
// by its name, until its code lands (file_emit).
static void call_emit(Term* m, Path* p, u32 last) {
  u32 f = m->x;
  u32 d = p->top;
  u32 t = m->a;
  u32 n = 0;
  u32 src[HEAD + 4] = {0};
  u32 move = 0;
  while (n < FUNS[f].head && TERMS[t].tag == TUP) {
    t = TERMS[t].b;
    n++;
  }
  n = n == FUNS[f].head ? n : 0;
  t = m->a;
  for (u32 i = 0; i <= n; i++) {
    u32 e = i < n ? TERMS[t].a : t;
    t     = i < n ? TERMS[t].b : t;
    p->itrs += i < n ? W_STEP : 0;
    src[i] = e && TERMS[e].tag == VAR ? var_use(TERMS[e].x, p) : d + i;
    if (e && TERMS[e].tag != VAR) {
      term_into(e, p);
    } else {
      slot_new(p);
    }
    move |= e && src[i] != (last ? i : d + i);
  }
  u32 to = FUNS[f].book ? (u32)(BOOK[FUNS[f].book - 1].code - CODE) : f;
  p->itrs += last ? W_MAT : W_CAL;
  u32 op  = (last ? OP_TCL : OP_CAL | L.size << 13) | n << 8 | move << 12;
  u64 at  = code_put(op, to, d, p->itrs);
  for (u32 i = 0; move && i <= n; i += 4) {
    code_put(src[i], src[i + 1], src[i + 2], src[i + 3]);
  }
  p->itrs = 0;
  p->top  = d + 1;
  if (!FUNS[f].book) {
    L.calls = list_new((u32)at + 1, L.calls);
  }
}

// Emits the operation m into the path's next slot: a number written is
// its second operand's, if it is under 2^32.
static void opr_into(Term* m, Path* p) {
  u32   d = slot_new(p);
  u32   a = term_emit(m->a, p);
  Term* b = &TERMS[m->b];
  p->itrs += m->x == OP_DIV || m->x == OP_MOD ? W_DIV : W_STEP;
  if (b->tag == NUM && !b->b) {
    p->itrs += W_STEP;
    code_put(m->x - OP_ADD + OP_ADD_K, d, a, b->x);
  } else {
    code_put(m->x, d, a, term_emit(m->b, p));
  }
  p->top = d + 1;
}

// Emits the code that leaves t's value in the path's next slot (t is no
// variable alone: term_emit gives its slot). The signs around t's core are
// a chain, which a `$` or a pair is born with, and anything else is put
// under.
static void term_into(u32 t, Path* p) {
  Term* m = &TERMS[t];
  u32   d = p->top;
  u32   s = d;
  u32   w = 0;
  u32   n = 0;
  for (; m->tag == INJ && n < 16; m = &TERMS[m->a]) {
    w |= m->x << n++;
  }
  switch (m->tag) {
    case ONE: {
      code_put(OP_CON, slot_new(p), w | 1 << n, 0);
      return;
    }
    case TUP: {
      slot_new(p);
      u32 a = term_emit(m->a, p);
      u32 b = term_emit(m->b, p);
      p->itrs += W_STEP;
      p->top   = d + 1;
      code_put(OP_TUP | (w | 1 << n) << 8, d, a, b);
      return;
    }
    case VAR: {
      s = var_use(m->x, p);
      slot_new(p);
      break;
    }
    case INJ: {
      term_into((u32)(m - TERMS), p);
      break;
    }
    case NUM: {
      p->itrs += W_STEP;
      code_put(OP_CON, slot_new(p), m->x, m->b);
      break;
    }
    case OPR: {
      opr_into(m, p);
      break;
    }
    default: {
      call_emit(m, p, 0);
      break;
    }
  }
  p->itrs += n ? W_STEP : 0;
  if (n && TYPES[m->type].tag == U64) {
    code_put(OP_NSG | (w | 1 << n) << 8, d, s, 0);
  } else if (n) {
    code_put(OP_SGN | w << 8, d, s, n);
  }
}

// Emits the code of the tree t of f along p: each λ takes the value in the
// next slot; a λ! leaves the pair's first part in its slot and the second
// in a new one; a λ{} takes the sign off in place, and goes to an arm,
// which takes a number out of its cell, or a sum out of its box. A
// body starts by erasing the values of its λ-x.s, and of the λ+x.s that it
// does not use.
static void tree_emit(u32 f, u32 t, Path p) {
  Term* m = &TERMS[t];
  for (; m->tag >= LAM && m->tag != MAT; m = &TERMS[m->a]) {
    u32  s = LISTS[p.todo].item;
    Type T = TYPES[m->type];
    p.todo = LISTS[p.todo].rest;
    if (m->tag == GET) {
      u32 b = slot_new(&p);
      p.itrs += W_STEP;
      p.todo  = list_new(s, list_new(b, p.todo));
      code_put(OP_GET | CELLS(T.a) << 8 | CELLS(T.b) << 9, s, b, 0);
      continue;
    }
    if (m->tag == LAM) {
      VARS[p.vars++] = (Var){m->x, m->type, m->b, 0, s, 0};
    }
  }
  if (m->tag != MAT) {
    for (u32 i = 0; i < p.vars; i++) {
      VARS[i].uses = 0;
    }
    term_count((u32)(m - TERMS));
    for (u32 i = 0; i < p.vars; i++) {
      Var* v = &VARS[i];
      if (v->mark != 1 && CELLS(v->type) && !v->uses) {
        p.itrs += W_ERA;
        code_put(OP_ERA, v->slot, v->type, 0);
      }
    }
  }
  if (m->tag == CAL) {
    call_emit(m, &p, 1);
    return;
  }
  if (m->tag != MAT) {
    u32   n = 0;
    u32   w = 0;
    Term* e = m;
    for (; e->tag == INJ && n < 16; e = &TERMS[e->a]) {
      w |= e->x << n++;
    }
    if (e->tag == ONE || (e->tag == NUM && !e->b && !n)) {
      p.itrs += (e->tag == NUM) * W_STEP;
      code_put(OP_RTK, e->tag == ONE ? w | 1 << n : e->x, p.itrs, 0);
      return;
    }
    u32 s = term_emit((u32)(m - TERMS), &p);
    code_put(OP_RET, s, p.itrs, 0);
    return;
  }
  u32 s    = LISTS[p.todo].item;
  u64 at   = code_put(OP_MAT, s, 0, 0);
  p.itrs  += W_MAT;
  for (u32 i = 0; i < 2; i++) {
    Term* a    = &TERMS[i ? m->b : m->a];
    u8    k    = TYPES[a->type].tag;
    u32   cell = (u32)(k == U64) << 31 | (u32)(k == SUM) << 30
               | (u32)(a->tag == MAT) << 29 | (u32)(a->tag == GET) << 28;
    CODE[at + 2 + i] = (u32)HERE | cell;
    if (a == TERMS) {
      u64 name = (u64)NAMES[f].text;
      code_put(OP_HLT, (u32)name, name >> 32, 2 * NAMES[f].size + i);
      continue;
    }
    tree_emit(f, (u32)(a - TERMS), p);
  }
}

// Emits the code of the function or constant x: its frame's slots and its
// head, then its tree's, whose argument is in slot 0.
static void fun_emit(u32 x) {
  u64  at = code_put(0, FUNS[x].head, 0, 0);
  Path p  = {FUNS[x].arg ? list_new(0, 0) : 0, 1, 0, 0};
  ADDR[x] = (u32)at;
  L.high  = 1;
  L.size  = FUNS[x].size;
  tree_emit(x, FUNS[x].tree, p);
  CODE[at] = L.high;
}

// Emits the code of each definition of the file at hand: the body's at
// BODY_AT, a kept file's where the Book's ends. Then each call of a
// function of the file lands where that function's code starts, and each
// entry gets its code.
static void file_emit(void) {
  HERE = L.loose ? BODY_AT : BOOK_CODE;
  for (u32 x = 1; x < NAMES_LEN; x++) {
    FUNS[x].head = FUNS[x].tree ? head_of(FUNS[x].tree) : FUNS[x].head;
  }
  for (u32 x = 1; x < NAMES_LEN; x++) {
    if (FUNS[x].tree) {
      fun_emit(x);
    }
  }
  for (u32 c = L.calls; c; c = LISTS[c].rest) {
    CODE[LISTS[c].item] = ADDR[CODE[LISTS[c].item]];
  }
  for (u32 n = BOOK_BASE; n < BOOK_LEN; n++) {
    Def* d = &BOOK[n];
    if (!d->type) {
      d->code = CODE + ADDR[name_id(d->name, d->size)];
    }
  }
}

// Run
// ===

// Erases v, of type t: a walk of the cells that it holds alone, each let go
// (the first of `gone`, which it returns) and counted in *n; DEAD has those
// left to see.
static u64 val_erase(Val v, u32 t, u64 gone, u64* n) {
  Val* sp = DEAD;
  *sp++   = v;
  *sp++   = t;
  while (sp > DEAD) {
    t = (u32)*--sp;
    v = *--sp;
    u32 k = NIL;
    u64 c = val_in(v, t, &k);
    u64 w = 2 * c;
    if (w < HEAP_RUN) {
      continue;
    }
    if (v & MANY && COUNT[c - HEAP_RUN / 2] > 1) {
      COUNT[c - HEAP_RUN / 2]--;
      continue;
    }
    for (u32 j = 0; j < 2; j++) {
      u32 u = word_type(k, HEAP + w, j);
      if (u) {
        *sp++ = HEAP[w + j];
        *sp++ = u;
      }
    }
    HEAP[w] = gone;
    gone    = w;
    ++*n;
  }
  return gone;
}

// A frame of the calls that wait: where its caller goes on, its frame,
// and what the stack weighed before the call.
typedef struct {
  u32* pc;
  Val* fp;
  u64  deep;
} Back;
static Back* BACK;

// Runs the function whose code is at `code` (def_code, or the body's
// entry) on arg, while FUEL lasts: 1, with its value in *out; or 0 if it
// fails: out of work, out of stack, or no arm (WHY says), and then no FUEL
// is left. These are a run's three verdicts, and each hangs on the run
// alone. After a 0 the heap is not sound until heap_back forgets the run's
// cells.
static int fun_call(u32* entry, Val arg, Val* out) {
#define X(op, text) &&op,
#define K(op, text) &&op##_K,
  static void* const DO[] = {
    &&GET, &&MAT, &&CON, &&TUP, &&SGN, &&NSG, &&CAL, &&TCL,
    &&DUP, &&ERA, &&RET, &&RTK, &&HLT, &&FIN, OPRS(X) NULL, OPRS(K)
  };
#undef X
#undef K
  u32*  pc   = entry;
  Val*  fp   = FLOW;
  Back* bp   = BACK;
  u64   fuel = FUEL;
  u64   bump = BUMP;
  u64   gone = GONE;
  u32   rung = 0;
  Val*  heap = HEAP;
  u32*  code = CODE;
  u32*  hold = COUNT;
  u64   deep = 0;
  u64   most = 0;
  u64   k;
  while (bump > HEAP_RUN + 2 * RUNGS[rung][0]) {
    rung++;
  }
  *bp   = (Back){FIN, FLOW, 0};
  fp[0] = arg;
  pc   += 4;
#define GO     goto *DO[*pc & 255]
#define NEXT   pc += 4; GO
#define PAY(n) if ((k = (n)) > fuel) goto WORK; fuel -= k
// w becomes a cell to build: the first let go, or the next of the bump.
#define CELL(w)                                         \
  if (gone) {                                           \
    w    = gone;                                        \
    gone = heap[w];                                     \
  } else {                                              \
    PAY(W_PEAK);                                        \
    w     = bump;                                       \
    bump += 2;                                          \
    rung += bump > HEAP_RUN + 2 * RUNGS[rung][0];       \
  }
// Pays the read of the cell at w, whose words are x and y; then, if v
// held it alone, lets it go, else it is held once less: and what it holds
// is held once more (bit 0 and 1 of `shares`: x and y are values with a
// cell).
#define TAKE(v, w, x, y, shares)                        \
  if ((w) < HEAP_RUN) {                                 \
    PAY(page_read((w) / 2));                            \
  } else {                                              \
    u32* c = &hold[((w) - HEAP_RUN) / 2];              \
    PAY(RUNGS[rung][1]);                                \
    if (!((v) & MANY) || *c == 1) {                     \
      heap[w] = gone;                                   \
      gone    = (w);                                    \
    } else {                                            \
      --*c;                                             \
      if ((shares) & 1) {                               \
        heap[w] = x = val_share(x);                     \
      }                                                 \
      if ((shares) & 2) {                               \
        heap[(w) + 1] = y = val_share(y);               \
      }                                                 \
    }                                                   \
  }
  GO;
// The GET at pc, of the pair v.
#define OPEN(v)                                         \
  {                                                     \
    u64 w = ((v) & ~MANY) >> ROW;                       \
    Val x = heap[w];                                    \
    Val y = heap[w + 1];                                \
    TAKE(v, w, x, y, pc[0] >> 8);                       \
    fp[pc[1]] = x;                                      \
    fp[pc[2]] = y;                                      \
  }
GET: {
    OPEN(fp[pc[1]]);
    NEXT;
  }
MAT: {
    u32 s = pc[1];
    Val v = fp[s];
    u32 t = pc[2 + (v & 1)];
    v = val_peel(v);
    for (;;) {
      if (UNLIKELY(t >> 30) && (t >> 31 || val_boxed(v))) {
        u64 w = (v & ~MANY) >> ROW;
        Val x = heap[w];
        Val y = 0;
        TAKE(v, w, x, y, t >> 30 & 1);
        v = x;
      }
      pc = code + (t & ARM);
      if (LIKELY(!(t >> 28 & 3))) {
        break;
      }
      if (t >> 28 & 1) {
        OPEN(v);
        NEXT;
      }
      t = pc[2 + (v & 1)];
      v = val_peel(v);
    }
    fp[s] = v;
    GO;
  }
CON: {
    fp[pc[1]] = pc[2] | (u64)pc[3] << 32;
    NEXT;
  }
TUP: {
    u64 w;
    CELL(w);
    heap[w]     = fp[pc[2]];
    heap[w + 1] = fp[pc[3]];
    fp[pc[1]]   = w << ROW | pc[0] >> 8;
    NEXT;
  }
SGN: {
    Val v = fp[pc[2]];
    u32 n = pc[3];
    u32 s = pc[0] >> 8;
    if (UNLIKELY(!val_room(v, n))) {
      // the signs go one at a time, innermost first, and each full row
      // goes in a box
      while (n--) {
        if (!val_room(v, 1)) {
          u64 w;
          CELL(w);
          heap[w]     = v;
          heap[w + 1] = 0;
          v = w << ROW | UNIT;
        }
        v = val_wrap(v, 1, s >> n & 1);
      }
      fp[pc[1]] = v;
      NEXT;
    }
    fp[pc[1]] = val_wrap(v, n, s);
    NEXT;
  }
NSG: {
    u64 w;
    CELL(w);
    heap[w]     = fp[pc[2]];
    heap[w + 1] = 0;
    fp[pc[1]]   = w << ROW | pc[0] >> 8;
    NEXT;
  }
CAL: {
    PAY(pc[3]);
    Val* frame = fp + pc[2];
    u32* to    = code + pc[1];
    u32  n     = pc[0] >> 8 & HEAD;
    u32* back  = pc + 4;
    u64  d     = deep + (pc[0] >> 13);
    if (d > most) {
      if (d > DEEP_MOST) {
        goto STACK;
      }
      PAY((d - most) * W_DEEP);
      most = d;
    }
    if (pc[0] >> 12 & 1 && !n) {
      frame[0] = fp[back[0]];
      back    += 4;
    } else if (pc[0] >> 12 & 1) {
      for (u32 i = 0; i <= n; i++) {
        frame[i] = fp[back[i]];
      }
      back += 4 + 4 * (n / 4);
    }
    *++bp = (Back){back, fp, deep};
    deep  = d;
    fp    = frame;
    pc    = to + 4 + 4 * n;
    GO;
  }
TCL: {
    PAY(pc[3]);
    u32* to = code + pc[1];
    u32  n  = pc[0] >> 8 & HEAD;
    Val  part[HEAD + 1];
    if (pc[0] >> 12 & 1 && n < 2) {
      Val a = fp[pc[4]];
      Val b = fp[pc[5]];
      fp[0] = a;
      fp[n] = n ? b : a;
    } else if (pc[0] >> 12 & 1) {
      // all the parts are read before any is written: a part's slot may
      // be another's place
      for (u32 i = 0; i <= n; i++) {
        part[i] = fp[pc[4 + i]];
      }
      for (u32 i = n + 1; i--;) {
        fp[i] = part[i];
      }
    }
    pc = to + 4 + 4 * n;
    GO;
  }
DUP: {
    fp[pc[1]] = val_share(fp[pc[1]]);
    NEXT;
  }
ERA: {
    u64 n = 0;
    if ((fp[pc[1]] & ~MANY) >> ROW >= HEAP_RUN) {
      gone = val_erase(fp[pc[1]], pc[2], gone, &n);
    }
    PAY(n * W_STEP);
    NEXT;
  }
RET: {
    PAY(pc[2]);
    fp[0] = fp[pc[1]];
    pc    = bp->pc;
    fp    = bp->fp;
    deep  = bp->deep;
    bp--;
    GO;
  }
RTK: {
    PAY(pc[2]);
    fp[0] = pc[1];
    pc    = bp->pc;
    fp    = bp->fp;
    deep  = bp->deep;
    bp--;
    GO;
  }
HLT: {
    const char* name = (const char*)(pc[1] | (u64)pc[2] << 32);
    snprintf(WHY, sizeof WHY, "%.*s has no arm for %c", (int)(pc[3] / 2),
             name, "-+"[pc[3] & 1]);
    goto FAIL;
  }
FIN: {
    *out = fp[0];
    BUMP = bump;
    GONE = gone;
    FUEL = fuel;
    return 1;
  }
#define OPR(op, e)        \
  op: {                   \
    u64 x = fp[pc[2]];    \
    u64 y = fp[pc[3]];    \
    fp[pc[1]] = (e);      \
    NEXT;                 \
  }                       \
  op##_K: {               \
    u64 x = fp[pc[2]];    \
    u64 y = pc[3];        \
    fp[pc[1]] = (e);      \
    NEXT;                 \
  }
  OPR(ADD, x + y)
  OPR(SUB, x - y)
  OPR(MLH, (u64)((unsigned __int128)x * y >> 64))
  OPR(MUL, x * y)
  OPR(DIV, y ? x / y : 0)
  OPR(MOD, y ? x % y : 0)
  OPR(AND, x & y)
  OPR(IOR, x | y)
  OPR(XOR, x ^ y)
  OPR(SHL, y < 64 ? x << y : 0)
  OPR(SHR, y < 64 ? x >> y : 0)
  OPR(EQL, 2 | (u64)(x == y))
  OPR(LTH, 2 | (u64)(x < y))
STACK:
  snprintf(WHY, sizeof WHY, "out of stack");
  goto FAIL;
WORK:
  snprintf(WHY, sizeof WHY, "out of work");
FAIL:
  BUMP = bump;
  GONE = gone;
  FUEL = 0;
  return 0;
}

// Room
// ====

// The rooms are plain memory, one span: the heap (the kept cells' part,
// which the state's file then holds (Keep), and the runs'); the runs'
// cells' counts and the erasures' walk, two words a cell; the code; the
// stack and its frames. Nothing opens a room: the system gives a page at
// its first touch, and the process holds it from then on.
static void rooms(void) {
  u64 runs = HEAP_SIZE - HEAP_RUN;
  u64 heap = 8 * HEAP_SIZE + 2 * runs + 16 * runs;
  u64 code = 4 * CODE_SIZE;
  u64 flow = 8 * FLOW_SIZE + sizeof(Back) * FLOW_SIZE;
  u8* room = mmap(NULL, heap + code + flow, PROT_READ | PROT_WRITE,
                  MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, MAP_FD, 0);
  if (room == MAP_FAILED) {
    machine_die("out of memory");
  }
  HEAP = (Val*)room;
  COUNT = (u32*)(HEAP + HEAP_SIZE);
  DEAD  = (Val*)(COUNT + runs / 2);
  CODE  = (u32*)(room + heap);
  FLOW = (Val*)(room + heap + code);
  BACK = (Back*)(FLOW + FLOW_SIZE);
}

// Library
// =======
//
// What a node asks of NanoBend: a Book that grows file by file and can go
// back (Mark), a body, a run under a count of work (fun_call), and, in
// Keep, values made and read by hand, and values that outlive the runs,
// sized.

// A file kept: its text, and where its entries and its types start.
typedef struct {
  const char* text;
  u32         book;
  u32         types;
} File;
static File* FILES;
static u32   FILES_LEN;
static u32   FILES_MAX;

// Where the Book stands: its types, its entries, its code, and the ends of
// the state's two files (Keep). Going back to a mark forgets the files kept
// after it.
typedef struct {
  u32 types;
  u32 book;
  u64 code;
  u64 end;
  u64 text;
} Mark;

static Mark book_mark(void) {
  Mark m = {TYPES_LEN, BOOK_LEN, BOOK_CODE, END, TEXT_END};
  return m;
}

static void book_undo(Mark m) {
  TYPES_LEN = m.types;
  BOOK_LEN  = m.book;
  BOOK_CODE = m.code;
  END       = m.end;
  TEXT_END  = m.text;
  while (FILES_LEN && FILES[FILES_LEN - 1].book >= m.book) {
    FILES_LEN--;
  }
}

// Opens the rooms, with state's files that have no name (Keep). The types'
// first room is the body's, for a type a byte of the longest file and two;
// the type of the numbers comes after it. The code starts with the run's
// end.
static void book_init(void) {
  rooms();
  keep_open(NULL);
  TYPES_LEN = FILE_MOST + 3;
  tables(TYPES_LEN + 1, 0, 0);
  type_num();
  FIN    = CODE;
  FIN[0] = OP_FIN;
}

// A load parses, checks and compiles a file. A node's verdicts must not
// hang on what it loaded before: a load starts from nothing (load_open),
// and leaves nothing of its own (load_shut). Nor on where the node's stack
// stands: a load recurses as deep as its file nests, and the process runs
// on one stack of LOAD_STACK bytes, made once (stack_main).
// With `entry`, the file is the body: *entry gets the code of its last
// definition (NULL: none), and *last its name and its two types, which
// stand until the next body is loaded.
typedef struct {
  const char* text;
  u32**       entry;
  Def*        last;
  int         ok;
} Load;

static void load_work(Load* l) {
  if (!sigsetjmp(TRAP, 1)) {
    load_open(l->text);
    L.loose     = l->entry != NULL;
    L.types_own = l->entry ? FILE_MOST + 2 : L.types_own;
    u32 last    = file_parse();
    file_check();
    file_emit();
    if (l->entry) {
      *l->entry = last ? CODE + ADDR[last] : NULL;
      *l->last  = (Def){NAMES[last].text, NAMES[last].size, 0,
                        FUNS[last].arg, FUNS[last].ret, 0};
    }
    l->ok = 1;
  }
}

static int load_run(const char* text, u32** entry, Def* last) {
  Load l = {text, entry, last, 0};
  TRAPPED = 1;
  load_work(&l);
  TRAPPED = 0;
  load_shut();
  return l.ok;
}

// Runs work(arg), the process's work, on the stack of the loads: a thread
// of LOAD_STACK bytes, made once.
static void stack_main(void* (*work)(void*), void* arg) {
  pthread_attr_t a;
  pthread_t      t;
  pthread_attr_init(&a);
  pthread_attr_setstacksize(&a, LOAD_STACK);
  if (pthread_create(&t, &a, work, arg)) {
    machine_die("out of memory");
  }
  pthread_join(t, NULL);
}

// Loads the file `text` and keeps it: each of its definitions takes the
// Book's next number, and its code stays. The Book keeps its entries, its
// types, its code and its text, which must stay in memory, if it added an
// entry (a file that adds none leaves nothing). Returns 1; or 0, with why
// in WHY, and the Book as it was.
static int book_load(const char* text) {
  Mark m  = book_mark();
  int  ok = load_run(text, NULL, NULL);
  if (!ok) {
    book_undo(m);
  } else if (BOOK_LEN > m.book) {
    BOOK_CODE = HERE;
    table(&FILES, &FILES_MAX, (u64)FILES_LEN + 1, sizeof *FILES);
    FILES[FILES_LEN++] = (File){text, m.book, m.types};
  }
  return ok;
}

// What a Defn's load pays: REACH_WORK, and REACH_BYTE a byte of its text.
#define REACH_WORK ((u64)1 << 12)
#define REACH_BYTE 190

// Loads the file `text` as the body, in place of the one before: the one
// file that is not kept, and takes no number. Returns 1, with *entry and
// *last; or 0, with why in WHY.
static int body_load(const char* text, u32** entry, Def* last) {
  u32 top   = TYPES_LEN;
  TYPES_LEN = 1;
  int ok    = load_run(text, entry, last);
  TYPES_LEN = top;
  return ok;
}

// The code of the Book's entry n.
static u32* def_code(u32 n) {
  return BOOK[n].code;
}
