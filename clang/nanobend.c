// NanoBend
// ====
//
// The Linear Language: first-order functions over units, sums and pairs,
// where a function uses each value once, unless a λ of it says that its
// variable is erased (λ-x.) or shared (λ+x.). It is HVM5 with no sups, no
// dups and no lambda values. A function with no such λ copies and erases
// nothing, and runs as if there were no collector and no reference count.
//
// This file is NanoBend's own compiler (repo NanoBend, nanobend_cmp.c with
// keep.c inside, its command left out), taken as a library: a Book that
// grows file by file, and a body (see Library, near the end).
//
// Each definition kept takes the Book's next number, and a later file,
// whose names are its own, names it by "@" and that number, where a name
// can stand: a type of another file is equal to itself only, and a
// function of another file is called by its number, never inlined. One
// file at a time is the body: loaded, run and replaced, it takes no
// number. An error is a verdict (fail jumps to TRAP), and a load that
// fails leaves the Book as it was, which can also go back to a mark
// (book_undo); a value may outlive the runs (val_keep), and no run writes
// its cells, so a run that fails is taken back by forgetting the cells it
// was given (heap_back); and a value may come from outside the program,
// so every pair taken apart is tested for being the only reference to a
// fresh cell (path_open).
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
// Evaluation
// ==========
//
//   f(v)        (e the body that f's λs reach on v, naming w ..)
//   ----
//   e[x ← w ..]
//
// Calls are strict: an argument is a value before its function runs. A run
// counts its work, the interactions:
//
//   1  a λ that takes a value: λx., λ-x., λ+x., λ$, λ!
//   1  a λ{}; the λ of the arm it goes to counts its own
//   1  an operation on numbers
//   1  each pair, each sign and each number written: a pair of a call's
//      argument too, though the call hands its parts, and a number that is
//      an operation's operand
//   1  a call that is not its body's last
//   0  a call that is its body's last, a `$`, an erasure
//
// Every use of a `λ+x.` variable but one counts 1, operand or not: on each
// path that runs, a variable used k times counts k - 1 (0 for k = 0). A
// constant's mention is a call: 0 when it is its body's last, 1 when not.
// Its body is paid at each mention either way. A path's counts are paid
// together (Path): before its call that is not last, and at its return,
// its last call or its missing arm.
//
// A run with a limit of work (FUEL) that would count past it ends, "out of
// work". Every cell is made by something that counts, so a run's cells
// are no more than its work; and each call counts, by itself or by its
// function's λ: no run goes on without end and counts nothing. A run that
// touches byte FLOW_MOST of its stack ends, "out of stack": the stack is
// thought to stay under 16 bytes a count, and 72 a byte of its files; that
// is measured, not proved.
//
// SPEC.md (section 6) says the language, its law, its numbers and what a
// run counts as the chain's rule. Here is what the compiled one does with
// them.
//
// Each definition is compiled, in one pass, to the processor's own code
// (Assembler). A call's frame is a window of the stack: word 0 is for the
// return address, and the next ones, its slots, are for the argument, the
// parts that the λs take out of it and the values the body builds, each
// in place of its first part. A slot's value lives in a register, and
// reaches the frame only when a call may need it there. A pair written
// takes the next cell; but a call whose argument writes every pair of its
// function's shape builds none of them: their parts come in slots
// (head_new). And a body's last call reuses its frame: a loop runs in
// constant stack, and moves only the slots that change.
//
// A value is one word. A number is its 64 bits. Any other's low half is a
// chain of up to CHAIN injections, the outermost lowest, under a leading 1;
// its high half is what they hold: nothing for "$", the heap cell of a
// pair, that of a number (under a sign, a number is the first word of a
// cell), or that of a box, the rest of a chain too long for one word. Types
// say which: no value has a tag, and matching a "-" or a "+" reads no
// memory. A sum's word has 1 to CHAIN signs, and a box has CHAIN: the λ{}
// that takes a word's only sign off a sum takes that sum's chain out of its
// box. So a value has one word, however it was made, and k signs in a row
// have (k - 1) / CHAIN boxes.
//
// Sharing
// -------
//
// A cell is two words: a pair's parts, a box's chain and a 0, or a number
// under a sign and a 0. The value that holds its address is the only
// reference to it, unless its MANY bit, the highest, says that there may be
// others. A number has no cell of its own: its copy shares nothing.
//
// - Each use of a variable but its body's last takes a copy of the value,
//   which shares its cell: the two are each one of MANY from then on, and
//   no memory is touched.
// - What is read through a shared reference is shared: a pair that is one
//   of many, taken apart, is left as it is, and its parts are marked where
//   they are read; a box's chain is marked so. Only what takes a cell apart
//   tests for it: a GET, and a λ{} that finds a box, whose chain it had to
//   load anyway. All other code runs as if nothing were shared.
// - An erasure has no code, and a run gives no cell back: a pair, a box or
//   a number under a sign takes the next fresh cell, always. So a cell's
//   address says how many were born before it in its run, on every
//   processor, however the code was made: a pair is born after its parts,
//   a sign after what is under it, a call's argument before its function
//   runs. A run's cells are forgotten together (heap_back).
//
// The far rule
// ------------
//
// A read of a cell of the runs is free while the cell is fresh: the cells
// born since the last heap_back, by the runs or by hand, less its number of
// birth are under WINDOW: it is one of the last WINDOW - 1. An older cell is
// of a page of CELL_PAGE cells, by its number of birth: its read is free if
// the page is hot, one of the last HOT that
// entered; else it is a cold read: the page enters, in the place of the one
// that entered HOT pages before it, COLD_WORK less is LEFT, and the page's
// cells are read, so that what is hot is in the processor's reach. A hot
// read moves nothing, and no birth is tested. LEFT is the user's: set to
// the work that a transaction may spend, and never by the engine, it makes
// the transaction pay the larger of its work and COLD_WORK a cold read; a
// cold read that finds less than that LEFT ends the run, out of work. The
// interpreted NanoBend counts no cold read. A kept cell's read is no cold
// one: it spends KEPT_WORK.
//
// The layout makes the test of a fresh cell one comparison. A value's bits
// 32 to 62 are the number of its cell in the heap plus WINDOW: the kept
// cells' numbers are under the runs' first, HEAP_RUN / 2, and a run's cell
// has that and its number of birth. The bump's register is the number of
// the next fresh cell. So the only reference to a fresh cell is the value
// whose high half, as a signed number, is over the bump: one that is no
// more leaves the written code by one branch (path_open), to a stub
// (stub_emit): one of many, which is negative; a kept one, under the bump
// always; or an old one. HP is the heap's address less 16 x WINDOW bytes: a
// cell is at HP + 16 x its value's number. A page's byte is 1 while it is
// hot (FLAGS, at FB + the value's number / CELL_PAGE), and RING has the hot
// pages in the order they entered.
//
// An instruction's time grows with no value's size. And each fresh cell is
// taken by what counts an interaction: a pair written, a sign over a
// number, a sign that fills a word (INJ: a box). So a
// run takes no more cells than it counts interactions: its heap is at most
// 16 bytes a unit of work. (Instructions are not interactions: a call runs
// each instruction of its function once at most, and counts its λs,
// however long its body is.)
//
// An operation on numbers is one instruction of the processor, on its
// operands' registers: its result takes the slot of an operand read for
// the last time, or a new one, and a number written is part of the
// instruction. A body's operations are counted with its λs. A
// comparison's result is a sum, around $, in a new slot.

#include <ctype.h>
#include <errno.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <signal.h>
#include <setjmp.h>
#include <time.h>

// macOS maps anonymous memory as one kernel object per 128 MB unless mmap's
// fd asks for 4 GB ones (HVM5's finding: ~800 objects cost more than a run).
// The code that the compiler writes runs where it was written: macOS has a
// thread say which of the two it does there (JIT), and the processor is
// told to forget what it had read there (FRESH).
#ifdef __APPLE__
#include <libkern/OSCacheControl.h>
#include <pthread.h>
#include <mach/vm_statistics.h>
#define MAP_FD      VM_FLAGS_4GB_CHUNK
#define JIT(run)    pthread_jit_write_protect_np(run)
#define FRESH(p, n) sys_icache_invalidate(p, n)
#else
#define MAP_FD      -1
#define MAP_JIT     0
#define JIT(run)    ((void)0)
#define FRESH(p, n) __builtin___clear_cache((char*)(p), (char*)(p) + (n))
#endif

// A function of the heap that its caller's code takes in (keep.c).
#define INRUN static inline __attribute__((always_inline))

// Types
// =====

typedef uint8_t  u8;
typedef uint32_t u32;
typedef unsigned long long u64;

typedef u64 Val;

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
// use it (its λ's b), how often the body numbered `body` does (checked) or
// still does (emitted: a shared one's), and its slot.
typedef struct {
  u32 name;
  u32 type;
  u32 mark;
  u32 uses;
  u32 slot;
  u32 body;
} Var;

// A function or a constant (arg = NIL), under its name's id, and its
// shape (head_new). One of another file has no tree here, and no shape:
// `book` is its number in the Book, and 1.
typedef struct {
  u32 arg;
  u32 ret;
  u32 tree;
  u32 book;
  u32 head;
} Fun;

// A list of slots, or of types: one, over the rest; and how many they are.
typedef struct {
  u32 item;
  u32 rest;
  u32 size;
} List;

// Where a path's code stands: the slots of the values still to take, the
// next one first; the slots that nothing holds, which the body's numbers
// take; how many slots are in use; how many variables are named; the
// interactions that it counts and has not paid yet: a return or a last call
// pays them, and so do a made call that is not last and a missing arm,
// before they run, and a term counts before its parts: no call, verdict or
// waiting frame's slot comes with a count unpaid;
// and where the frame starts of the made call whose arguments it writes,
// the outermost such that is not last (0: none).
typedef struct {
  u32 todo;
  u32 cell;
  u32 top;
  u32 vars;
  u32 itrs;
  u32 way;
} Path;

// Where the machine stands, at the code's end: the registers of the slots
// that are free, and for each of the others its slot (held); those whose
// slots the frame does not have (dirty); those that the instruction at hand
// reads or writes (busy), and where the next one to give up is looked for
// (hand); the highest slot that the path's instructions name (high), and
// the highest that its code touched in the frame (seen); whether the
// frame's word 0 has the return address (link).
typedef struct {
  u32 free;
  u32 dirty;
  u32 busy;
  u32 hand;
  u32 high;
  u32 seen;
  u32 link;
  u32 held[16];
} Regs;

// A rare case of an instruction, its code out of line: the jump to it, at
// `site`, and where the stub goes `back`; what it does (`kind`), to the
// value in the register r; the slot s that takes the result (0: none); a
// and b, the slots that take a pair's parts, in the registers x and y (t:
// which of them are shared with the pair), or a chain's signs and how
// many; and whether its path's frame has the return address; how `high`
// it named the stack. A scratch register, as r, x or y, says that its slot
// is in the frame.
typedef struct {
  u32 site;
  u32 back;
  u32 kind;
  u32 r;
  u32 s;
  u32 a;
  u32 b;
  u32 x;
  u32 y;
  u32 t;
  u32 link;
  u32 high;
  u32 load;
} Stub;

// A jump to code not written yet: where it is (`site`), and where it was
// first (`cond`): one that its target is too far from goes on from an island.
typedef struct {
  u32 site;
  u32 cond;
} Jump;

// A call's jump, at `site`, to the code of the node `tree`, or with BOOKED
// to that of the Book's entry of that number; and `slot`, the bytes kept
// for a far jump to it, should the call's own not reach.
#define BOOKED ((u32)1 << 31)
typedef struct {
  u32 site;
  u32 tree;
  u32 slot;
} Site;

// An instruction is an operation and its operands. It is no data: emitted,
// it is machine code (code_emit).
//   MAT s t _ w  s is -x or +x: becomes x in the arm; the w arm's code comes
//                next, and the other sign jumps (t: tree_emit's)
//   GET s a b t  s is (x, y): a becomes x, b becomes y; if s shares its
//                cell, the parts are shared: those of t that may have cells
//   ONE s w      s becomes w, a chain around $
//   INJ s w n t  s, of type t, becomes s under the n injections of w; a
//                number is boxed: the first word of a new cell
//   TUP s d w    s becomes (s, d), in a new cell, under the chain w
//   MOV d s      d becomes s
//   CAL f s n m a  m becomes s; then s becomes f's result, run n slots up,
//                  on the a values of its first slots; f is a node, or
//                  with BOOKED the Book's entry of that number
//   TCL f s k d a  d becomes s; then returns f's result, of its a first
//                  slots; counts k interactions
//   RET s k      returns s; counts k interactions
//   RTO w k      RET, of w, a chain around $
//   HLT a b n k  an error, after k interactions: the function whose name is
//                the n / 2 bytes at the address of halves a and b has no arm
//                for - (n even) or + (n odd)
//   PAY k        counts k interactions
//   DUP d s t    d becomes a copy of s, of type t, which shares its cell
//   LIT c l h    c becomes the number of halves l and h
//   ADD c a b    c becomes the number a + b: so each operation of OPRS that
//                gives a number. EQL d a b: d becomes -$, or +$ if a == b;
//                so LTH. Each has two more:
//   ADD_R c a l h  of a and the number of halves l and h
//   ADD_L c b l h  of that number and b
// A function's code opens with one GET per pair of its shape, which leave
// the argument in parts (head_new). A call whose argument writes all those
// pairs skips the GETs, and moves in the parts. A call enters its
// function's tree at its code (ADDR), or past the GETs.
//
// The operations on numbers: each one's instruction, and how it is written
// (its value: Numbers, above); EQL and LTH give a sum.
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

#define X(op, text) OP_##op, OP_##op##_R, OP_##op##_L,
enum {
  OP_MAT, OP_GET, OP_ONE, OP_INJ, OP_TUP, OP_MOV, OP_CAL, OP_TCL, OP_RET,
  OP_RTO, OP_HLT, OP_DUP, OP_PAY, OP_LIT,
  OPRS(X)
  OP_END,
};
#undef X

// The operands of an instruction under OP_ADD that are slots (or a CAL's
// n): bit k - 1 for operand k. An operation's are its first 3, or its
// first 2 before a number's halves.
static const u8 SLOTS[] = {1, 7, 1, 1, 3, 3, 14, 10, 1, 0, 0, 3, 0, 1};

// What a stub does: it calls a helper (Evaluator), by its number, or its
// own code takes apart a pair that is one of many (END); or it leaves the
// run (OUT).
enum {
  HELP_BOX, HELP_SIGN, HELP_HALT, HELP_READ, HELPS,
  STUB_END = HELPS, STUB_OUT,
};

// Globals
// =======

// A file is under FILE_MOST bytes, as the interpreted NanoBend's: the one
// size that both refuse a file by, with the same words.
#ifndef FILE_MOST
#define FILE_MOST ((u64)1 << 16)
#endif
// The loads run on a stack of their own, of STACK_SIZE bytes: more than
// the longest file needs, as test/stack.py says by the frames that the C
// compiler made. Under it is a closed span that no one frame is as long
// as, DEEP_SIZE bytes: a touch of it is of a build that test/stack.py
// fails, and ends the process (machine_die).
#ifndef STACK_SIZE
#define STACK_SIZE ((u64)1 << 32)
#endif
#define DEEP_SIZE (16 * FILE_MOST)
// The room of code's bytes: all that a far jump reaches. Its code is under
// CODE_MOST bytes, the room less what a far jump reaches: the load that
// passes it ends the process (machine_die).
#define CODE_SIZE ((u32)1 << 31)
#define CODE_MOST (CODE_SIZE - (1 << 27))
#define HEAP_SIZE ((u64)1 << 32) // words: 32 GB, all that a value addresses
#define HEAP_RUN  (HEAP_SIZE / 2) // where the runs' cells start (Keep)

// The words past a stack's cap that no frame reaches over.
#ifndef GUARD
#define GUARD ((u64)1 << 24)
#endif

// A name's text, as the two arguments of a "%.*s".
#define NAME(x) (int)NAMES[x].size, NAMES[x].text

#define CHAIN 31
#define FULL  ((u64)1 << CHAIN)
#define HIGH  (~(u64)0 << 32)
#define UNIT  ((Val)1)
#define MANY  ((Val)1 << 63)
// The far rule's numbers, each a power of 2: a cell is fresh while the
// cells born less its number are under WINDOW; then it is of a page of
// CELL_PAGE cells, hot while among the last HOT entered; a cold read counts
// COLD_WORK.
#define WINDOW    ((u64)1 << 18)
#define CELL_PAGE 1024
#define HOT       256
#define COLD_WORK 256
// In a cell's count: the cell is of a kept value (Keep), and no run writes
// it or its count. It is under HEAP_RUN, and the kept cells end WINDOW cells
// before it: bit 62 of its value is clear. A run spends KEPT_WORK, a power
// of 2, before it reads one.
#define KEPT  ((u32)1 << 31)
#define KEPT_WORK 128
#define ANY   2

// Whether a value of type t may have a cell: a pair has, a sum may.
#define CELLS(t) (TYPES[t].tag >= SUM)

// The register of each slot under HINTS, if the machine holds it in one:
// true where that register's slot is this one.
#ifndef HINTS
#define HINTS 4096
#endif

// What a load has at hand, and no more: all of it is zero when a load
// starts (load_open), so no load finds what another left.
static struct {
  // The file, where its text ends, and where its parser is.
  const char* src;
  const char* src_end;
  const char* p;
  // The file's own tables (temp: load_open). The names, and under each
  // name's id its alias and its function; the terms, and where each one's
  // code is; of each type of the file, the one found equal to it; of each
  // body, checked, the list of the shared variables that it uses, each
  // before how often (tree_check). The variables in scope, those of the
  // function at hand from 0.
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
  u32*  uses;
  Var*  vars;
  u32   vars_len;
  // The file's unit: its first type, how many types are its own (the
  // body's are the first room of TYPES, a kept file's all those from its
  // first on), where its code starts in its room, the Book's length before
  // it, and whether it is the body.
  u32   types_from;
  u32   types_own;
  u32   book_base;
  u32   loose;
  // The body at hand: its number; of the `once` variables in scope that a
  // body uses once, those it has not yet, and its uses too many (odd);
  // the shared variables it uses, each before its count (USES).
  u32   body;
  u32   once;
  u32   odd;
  u32   used;
  // The instructions written, 5 a piece: the words they take in the
  // interpreted NanoBend, whose inlines these counts decide; the last one,
  // and where its code is.
  u32   code_len;
  u32   last[5];
  u32   last_at;
  // How many stubs have no code yet (STUBS).
  u32   stubs_len;
  // The jumps to code not written yet, the innermost last: from
  // jumps_near on, as first written. The calls: those under calls_pooled
  // have their slots. Both grow when they are full, and end with the load.
  Jump* jumps;
  u32   jumps_len;
  u32   jumps_near;
  u32   jumps_max;
  Site* calls;
  u32   calls_len;
  u32   calls_pooled;
  u32   calls_max;
  // The slot of a comparison's sum that the processor still holds as what
  // its last comparison says (0: none), and the condition that makes it +$.
  u32   held_slot;
  u32   held_cond;
  // The machine where the code is written: one, as the code has one end. A
  // λ{}'s second arm starts from what the first started from, and a `$`
  // taken back from what stood before it: each keeps it aside, and nothing
  // else copies it.
  Regs  now;
  u8    where[HINTS];
} L;
#define SRC          L.src
#define SRC_END      L.src_end
#define P            L.p
#define NAMES        L.names
#define NAMES_LEN    L.names_len
#define NAMES_MAX    L.names_max
#define ALIAS        L.alias
#define FUNS         L.funs
#define TERMS        L.terms
#define TERMS_LEN    L.terms_len
#define TERMS_MAX    L.terms_max
#define ADDR         L.addr
#define SAME         L.same
#define USES         L.uses
#define VARS         L.vars
#define VARS_LEN     L.vars_len
#define BOOK_BASE    L.book_base
#define BODY         L.body
#define ONCE         L.once
#define ODD          L.odd
#define USED         L.used
#define CODE_LEN     L.code_len
#define LAST         L.last
#define LAST_AT      L.last_at
#define STUBS_LEN    L.stubs_len
#define JUMPS        L.jumps
#define JUMPS_LEN    L.jumps_len
#define JUMPS_NEAR   L.jumps_near
#define CALLS        L.calls
#define CALLS_LEN    L.calls_len
#define CALLS_POOLED L.calls_pooled
#define HELD_SLOT    L.held_slot
#define HELD_COND    L.held_cond
#define NOW          L.now
#define WHERE        L.where

// What outlives a load: the types of the files kept, in the order they
// came, and the Book (below). The lists are a load's own. *_MAX is the
// entries a table has room for (tables).
static Type* TYPES;
static u32   TYPES_LEN = 1;
static u32   TYPES_MAX;
static u32   NUMS; // the type of the numbers, once the file has it
// Whether a value's cell may be one of many: shared outside. The command,
// whose values are all its own, starts it at 0: 1 once a variable is used
// twice.
static u32   SHARED = 1;
static List* LISTS;
static u32   LISTS_LEN = 1;
static u32   LISTS_MAX;
// The machine code: one room of CODE_SIZE bytes, and where its next byte
// goes. It starts with the helpers' doors, the runs' entry and the leap
// (room_new): FROM is where the files' code starts, DOOR where the code of
// each helper's call does, OUT that of a run's end with no fuel left;
// ENTRY is the runs' entry, and LEAP the code that calls a C function on
// another stack. WAITS are its calls into the Book, to land (reach). MADE
// counts the times heap_back emptied it: no address of the files' code (an
// entry, def_code) lasts past one.
static Site* WAITS;
static u32   WAITS_LEN;
static u32   WAITS_MAX;
static u8*  CODE;
static u32  HERE;
static u32  FROM;
static u64  MADE = 1;
static u32  DOOR[HELPS];
static u32  OUT;
static u8*  ENTRY;
static u8*  LEAP;
// The stubs with no code yet. Their table never fills: over a quarter of
// it, code_far gives them their code, and until it is called again at most
// 2 are made: the one of an arm's last instruction, and that of the cell
// or box the next arm opens (tree_emit); or any other template's one. A
// stub's code makes none.
#ifndef MAX_STUBS
#define MAX_STUBS (1 << 16) // test/run.sh makes it small
#endif
static Stub STUBS[MAX_STUBS];

static Val* HEAP;
static Val* FLOW;
static u64  BUMP = HEAP_RUN / 2; // the number of the next fresh cell
static u64  LEFT = ~(u64)0;      // what the cold reads may still count
static u8*  FLAGS;               // a byte a page: 1 if hot
static u32  RING[HOT + 1];       // the hot pages (0: none); how many entered
static u32  ENTER;               // the code of a cold read's entry
static u64  READS[5];            // a build that tells (TELL): reads, by kind
// The cells born since the last heap_back.
#define BORN (BUMP - HEAP_RUN / 2)
// The cells that the kept values gave back (Keep): a keep takes them
// before fresh ones. The command keeps nothing, and has none.
static u32* FREE;
static u64  FREE_LEN;
// The cells of the tree under each cell, once counted (0: not yet).
static u64* SIZE;
static u64  FUEL = ~(u64)0;

// The Book: an entry a definition kept, by its number: where its name
// stands in its file's text, which stays while it does; an alias's type,
// or else a function's two types (arg = NIL: a constant's) and where its
// code starts.
typedef struct {
  const char* name;
  u32         size;
  u32         type;
  u32         arg;
  u32         ret;
  u8*         code;
} Def;
static Def* BOOK;
static u32  BOOK_LEN;
static u32  BOOK_MAX;

// Where an error jumps to, if a load or a run is on (TRAPPED), and why.
// PATH is the command's file, if this is the command.
static sigjmp_buf TRAP;
static int        TRAPPED;
static char       WHY[256];
static const char* PATH;

// The closed span under the loads' stack (stack_run).
static char* DEEP;

#define X(op, text) text,
static const char* const OPR_TEXT[] = {OPRS(X)};
#undef X

// Prelude
// =======

// Says why, with the line of `at` if it is in the file at hand (NULL: no
// line). With a load or a run on, in WHY, and jumps to TRAP. With none, or
// in the command, whose file is PATH, on stderr, after that name, and the
// process ends.
_Noreturn static void fail(const char* at, const char* fmt, ...) {
  u32 line = at && at >= SRC && at <= SRC_END;
  int n    = 0;
  for (const char* s = SRC; line && s < at; s++) {
    line += *s == '\n';
  }
  va_list ap;
  va_start(ap, fmt);
  if (PATH || !TRAPPED) {
    fflush(stdout);
    fprintf(stderr, line ? "%s:%u: " : "%s: ", PATH ?: "nanobend", line);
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
  PATH    = NULL;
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
// The bits' tables are for `most` bytes, if that is more.
static void load_open(const char* text, u64 most) {
  u64 n = strlen(text);
  memset(&L, 0, sizeof L);
  SHARED = 0;
  if (n >= FILE_MOST) {
    fail(NULL, "the program is too big");
  }
  most = most > n ? most : n;
  u64   vars = most + 1;
  char* at   = malloc((most + 3) * (sizeof *NAMES + sizeof *TERMS +
                                    sizeof *FUNS + sizeof *ALIAS +
                                    sizeof *ADDR + sizeof *SAME +
                                    sizeof *USES) +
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
  USES   = SAME + most + 3;
  NAMES[0] = (Name){0};
  TERMS[0] = (Term){0};
  SRC          = text;
  SRC_END      = text + n;
  P            = text;
  NAMES_LEN    = 1;
  NAMES_MAX    = most + 3;
  TERMS_LEN    = 1;
  TERMS_MAX    = most + 1;
  LISTS_LEN    = 1;
  L.types_from = TYPES_LEN;
  L.types_own  = ~0u;
  BOOK_BASE    = BOOK_LEN;
  tables(TYPES_LEN + most + 2, BOOK_LEN + n, n);
}

// Ends the load: its own tables are freed, and nothing is at hand.
static void load_shut(void) {
  free(L.temp);
  free(JUMPS);
  free(CALLS);
  memset(&L, 0, sizeof L);
}

// Val
// ===

static inline Val val_peel(Val v) {
  return (v & HIGH) | ((u32)v >> 1);
}

// v under the n injections of w, which fit.
static inline Val val_wrap(Val v, u32 n, u32 w) {
  return (v & HIGH) | ((u32)v << n) | w;
}

static inline Val val_cell(u32 loc) {
  return (Val)(loc / 2 + WINDOW) << 32 | UNIT;
}

// The number of v's cell in the heap (0: it has none).
static inline u32 val_loc(Val v) {
  return v >> 32 ? (u32)((v << 1 >> 33) - WINDOW) : 0;
}

// The cell of the heap that v refers to.
static inline Val* val_at(Val* heap, Val v) {
  return heap + 2 * (u64)val_loc(v);
}

// Show
// ====

// Prints v of type t. FLOW holds what is left to print, the next on top:
// under its type, the second part of a pair whose first is being printed,
// and NIL, the end of a pair. U, the sum shown before T, guesses the next,
// looked up if wrong: a number's digits alternate two sums. A U64 is shown
// in decimal. The text goes in SHOW, as far as it has room, or to stdout
// if there is no SHOW.
static char* SHOW;
static u64   SHOW_LEN;
static u64   SHOW_MAX;

static void show_put(char c) {
  if (!SHOW) {
    putchar_unlocked(c);
  } else if (SHOW_LEN < SHOW_MAX) {
    SHOW[SHOW_LEN++] = c;
  }
}

static void val_show(Val v, u32 t) {
  Val*  sp = FLOW;
  Type* U  = TYPES;
  for (;;) {
    if (SHOW && SHOW_LEN >= SHOW_MAX) {
      return;
    }
    Type* T = &TYPES[t];
    if (T->tag == SUM) {
      do {
        v = (u32)v == UNIT ? val_at(HEAP, v)[0] : v;
        t = v & 1 ? T->b : T->a;
        show_put("-+"[v & 1]);
        v = val_peel(v);
        v = TYPES[t].tag == U64 ? val_at(HEAP, v)[0] : v;
        Type* S = T;
        T = U;
        U = S;
      } while (t == T - TYPES);
      continue;
    }
    if (T->tag == AND) {
      Val* cell = val_at(HEAP, v);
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
  FUNS[x]  = (Fun){.arg = d.arg, .ret = d.ret, .book = d.type ? 0 : n + 1};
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
      while (x < OP_END - OP_ADD && !take(OPR_TEXT[x / 3])) {
        x += 3;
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
    FUNS[x].tree = tree_parse();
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
  if (!type_own(t)) {
    return t;
  }
  u32* same = &SAME[t - L.types_from];
  return *same ? *same = type_root(*same) : t;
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
        USED    = v->mark == ANY ? list_new(m->x, list_new(0, USED)) : USED;
      }
      v->uses++;
      ODD    += v->mark != ANY && v->uses > v->mark;
      ODD    -= v->mark == 1 && v->uses == 1;
      SHARED |= v->uses > 1 && TYPES[v->type].tag >= SUM;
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
    USED = 0;
    term_check(t, FUNS[f].ret);
    USES[t] = USED;
    for (u32 u = USED; u; u = LISTS[u].rest) {
      u32 x = LISTS[u].item;
      u = LISTS[u].rest;
      LISTS[u].item = VARS[x].uses;
    }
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
      VARS[n] = (Var){m->x, T, m->b, 0, 0};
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

// Which parts of a pair of type t may have cells: 1 its first, 2 its second.
static u32 type_dups(u32 t) {
  return CELLS(TYPES[t].a) | CELLS(TYPES[t].b) << 1;
}

// Keep: what the node does with values outside the runs: what a cell is by
// its value's type, the values made and read by hand, and the values kept.
//
// An engine gives it these, on the heap between its runs:
static u32  hand_new(void);          // a cell that nothing holds
static Val  hand_box(Val v);         // v, a full chain, in a box
static Val  hand_get(Val v);         // the chain out of its box v
static Val  hand_num(Val v);         // the number out of its cell v
static void hand_end(Val v, Val* a, Val* b, u32 f); // the pair v apart, for
                                     // good: f says which parts have cells
static void hand_free(Val v, u32 t); // one reference less to v, of type t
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
INRUN u32 val_in(Val v, u32 t, u32* k) {
  Type T = TYPES[t];
  if (T.tag < SUM || !(v >> 32)) {
    return 0;
  }
  while (T.tag == SUM && (u32)v != UNIT) {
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

// Val, by hand
// ------------

// A value is made and read by its type. A number is its 64 bits, and needs
// no call.
static Val val_pair(Val a, Val b) {
  u32 loc = hand_new();
  HEAP[loc + 0] = a;
  HEAP[loc + 1] = b;
  return val_cell(loc);
}

// v, of type t, under one more sign: side 0 is "-", 1 is "+". A number
// goes in a cell, and a full chain is boxed.
static Val val_sign(Val v, u32 t, u32 side) {
  v = TYPES[t].tag == U64 || v & FULL ? hand_box(v) : v;
  return val_wrap(v, 1, side);
}

// Takes the outermost sign off *v, of the sum type t, and returns its
// side: a number then comes out of its cell, and a sum left no sign in
// its word out of its box.
static u32 val_side(Val* v, u32 t) {
  u32 side = *v & 1;
  Val w    = val_peel(*v);
  u32 tag  = TYPES[side ? TYPES[t].b : TYPES[t].a].tag;
  *v = tag == U64 ? hand_num(w)
       : tag == SUM && (u32)w == UNIT ? hand_get(w) : w;
  return side;
}

// Takes the pair v, of type t, apart, for good (OPEN_PAIR: by its first).
static void val_open(Val v, u32 t, Val* a, Val* b) {
  u32 f = t == OPEN_PAIR ? CELLS(OPEN_TYPE(val_at(HEAP, v)[0])) << 1
                         : type_dups(t);
  hand_end(v, a, b, f);
}

static void val_drop(Val v, u32 t) {
  hand_free(v, t);
}

// The same three readings of a value that stays whole: its outermost side
// (and *v without it), and a pair's two parts.
static u32 val_peek(Val* v, u32 t) {
  u32 side = *v & 1;
  Val w    = val_peel(*v);
  u32 tag  = TYPES[side ? TYPES[t].b : TYPES[t].a].tag;
  *v = tag == U64 || (tag == SUM && (u32)w == UNIT) ? val_at(HEAP, w)[0] : w;
  return side;
}

static Val val_fst(Val v) {
  return val_at(HEAP, v)[0];
}

static Val val_snd(Val v) {
  return val_at(HEAP, v)[1];
}

// The text of v, of type t, in the `room` bytes at text: cut if longer.
static void val_text(Val v, u32 t, char* text, u64 room) {
  SHOW     = text;
  SHOW_LEN = 0;
  SHOW_MAX = room - 1;
  val_show(v, t);
  text[SHOW_LEN] = 0;
}

// Keep
// ----
//
// A value kept (val_keep) outlives the runs. The heap is two parts of the
// same cell numbers: the kept cells are in the words under HEAP_RUN, and
// a run's from there on. A kept cell is KEPT: no run writes it, or its
// count. A reference to a kept cell is one of MANY, so a run that takes
// the value apart reads it, and builds what it makes of it in cells of its
// own. So all that the runs wrote since the last keep is in their part:
// forgetting it (heap_back) takes the runs back, and keeping a value
// copies what it reaches there into kept cells. A kept cell's count is of
// its holders: the kept cells that refer to it, and whoever holds it by
// hand (val_hold, val_lose).

// A size stops here. Over it, in a kept cell's SIZE: whether the cell's
// first word, and its second, is a value's (WORD): no number's 64 bits, and
// not the 0 after a box's word or a number's. So a kept cell is read with
// no type (val_keep).
#define SIZE_MOST ((u64)1 << 61)
#define WORD(i)   ((u64)1 << (62 + (i)))

// The kept part's next fresh cell: a keep takes it when no kept cell is
// free.
static u64 KEPT_BUMP = 2;
// The cells that a walk has yet to see; val_keep's, each under what it is.
static u32* WALK;
static u64  WALK_LEN;
static u64  WALK_ROOM;

static void walk_push(u32 cell) {
  if (WALK_LEN == WALK_ROOM) {
    WALK_ROOM = WALK_ROOM ? 2 * WALK_ROOM : 1024;
    WALK      = realloc(WALK, WALK_ROOM * sizeof *WALK);
  }
  WALK[WALK_LEN++] = cell;
}

// The count of a cell: the counts follow the heap.
static u32* cell_refs(u32 cell) {
  return (u32*)(HEAP + HEAP_SIZE) + cell;
}

// The cells of the kept value v, no number, as a tree: a pair, a number
// under a sign and a box are one cell each, and a cell counts once for
// each path that reaches it.
static u64 val_size(Val v) {
  return val_loc(v) ? SIZE[val_loc(v)] & (WORD(0) - 1) : 0;
}

// One more holder of the kept value v, no number.
static Val val_hold(Val v) {
  *cell_refs(val_loc(v)) += val_loc(v) != 0;
  return v;
}

// One holder less of the kept cell `at` (0: none). A cell that nothing
// holds is free as it is: it holds its parts until a keep takes it again,
// so no loss is a walk. A cell that waits so is under a free one: when
// FREE is empty, every kept cell is in use.
static void cell_lose(u32 at) {
  if (at && --*cell_refs(at) == KEPT) {
    FREE[FREE_LEN++] = 2 * at;
  }
}

// One holder less of the kept value v, no number, after a heap_back.
static void val_lose(Val v) {
  heap_back();
  cell_lose(val_loc(v));
}

// The work of keeping v, of type t: KEEP_WORK for each cell of it that is
// not kept yet, once for each path that reaches the cell, as a size counts
// it: more than the keep of that cell and its loss to come take of the
// machine. A kept cell is not entered: it was paid for when it was kept.
// The work is taken from FUEL: 1; or 0 when FUEL does not last, out of
// work (WHY says): the walk ends there, no FUEL is left, and nothing was
// written.
#define KEEP_WORK 256
static int val_pay(Val v, u32 t) {
  u32 k = NIL;
  walk_push(val_in(v, t, &k));
  walk_push(k);
  while (WALK_LEN) {
    u32  k    = WALK[--WALK_LEN];
    u32  at   = WALK[--WALK_LEN];
    Val* cell = HEAP + 2 * (u64)at;
    if (at >= HEAP_RUN / 2) {
      if (FUEL < KEEP_WORK) {
        WALK_LEN = 0;
        FUEL     = 0;
        snprintf(WHY, sizeof WHY, "out of work");
        return 0;
      }
      FUEL -= KEEP_WORK;
      for (u32 i = 0; i < 2; i++) {
        u32 w = word_type(k, cell, i);
        u32 u = NIL;
        walk_push(w ? val_in(cell[i], w, &u) : 0);
        walk_push(u);
      }
    }
  }
  return 1;
}

// Keeps the value at v, of type t, and returns its size. Each cell that v
// reaches and is not kept is copied into a kept one (a free one, its parts
// lost now, or the next fresh one), the copy's only holder the reference
// that found it, now one of MANY to the copy. The copy holds its parts, the
// words that its type says are values (its SIZE says which from now on),
// and its size is counted after theirs (a size stops at SIZE_MOST). A cell
// kept already has one more holder, and is not entered. Nothing is written
// in the runs' part, so a cell there that two paths reach is copied twice:
// as a size counts it, and as val_pay paid for it. A value that a run made
// is paid for before it is kept, so its copy is as long as its pay (unpaid,
// a shared value's keep is as long as its paths are many). The walk has
// each reference found, under its type (word 0 is *v meanwhile), and each
// copy, with KEPT, to count its size after its parts. Then the runs' cells
// are forgotten.
static u64 val_keep(Val* v, u32 t) {
  u32 k = NIL;
  HEAP[0] = *v;
  walk_push(0);
  walk_push(t);
  while (WALK_LEN) {
    u32 t   = WALK[--WALK_LEN];
    u32 at  = WALK[--WALK_LEN];
    u32 old = at & KEPT ? 0 : val_in(HEAP[at], t, &k);
    if (at & KEPT) {
      Val* cell = HEAP + 2 * (u64)(at &= ~KEPT);
      u64  size = 1;
      for (u32 i = 0; i < 2; i++) {
        size += SIZE[at] & WORD(i) ? val_size(cell[i]) : 0;
      }
      SIZE[at] |= size < SIZE_MOST ? size : SIZE_MOST;
    } else if (old && old < HEAP_RUN / 2) {
      ++*cell_refs(old);
    } else if (old) {
      if (!FREE_LEN && KEPT_BUMP == HEAP_RUN - 2 * WINDOW) {
        machine_die("out of memory");
      }
      u64  loc  = FREE_LEN ? FREE[--FREE_LEN] : (KEPT_BUMP += 2) - 2;
      Val* cell = HEAP + loc;
      for (u32 i = 0; i < 2; i++) {
        cell_lose(SIZE[loc / 2] & WORD(i) ? val_loc(cell[i]) : 0);
      }
      memcpy(cell, HEAP + 2 * (u64)old, 2 * sizeof *cell);
      HEAP[at] = (val_cell((u32)loc) ^ UNIT) | MANY | (u32)HEAP[at];
      *cell_refs(loc / 2) = KEPT | 1;
      SIZE[loc / 2]       = 0;
      walk_push(loc / 2 | KEPT);
      walk_push(NIL);
      for (u32 i = 0; i < 2; i++) {
        u32 w = word_type(k, cell, i);
        if (w) {
          SIZE[loc / 2] |= WORD(i);
          walk_push(loc + i);
          walk_push(w);
        }
      }
    }
  }
  *v      = HEAP[0];
  HEAP[0] = 0;
  heap_back();
  return val_in(*v, t, &k) ? val_size(*v) : 0;
}

// A copy of v. Its cell, if it has one, is shared: each reference to it is
// one of many from now on.
static Val val_dup(Val v) {
  return v >> 32 ? v | MANY : v;
}

// The chain out of its box v: shared, if the box is.
static Val box_get(Val v) {
  Val w = val_at(HEAP, v)[0];
  return v & MANY ? val_dup(w) : w;
}

// A read, in a build that tells them (TELL): of a fresh cell by its only
// reference, by one of many; of an old one, by each; of a kept one.
static Val cell_seen(Val v) {
  u64 cell = v << 1 >> 33;
  READS[cell < HEAP_RUN / 2 + WINDOW ? 4 : (v >> 63) + 2 * (cell <= BUMP)]++;
  return v;
}

// What keep.c asks of an engine, on the heap between the runs: the written
// code does these in its own instructions. A cell is the next of the bump,
// which no run under its cap takes past the heap (Room), and none is given
// back: heap_back forgets them all. A box's second word is 0. A cell made
// by hand is born as a run's: it has the next number.
static u32 hand_new(void) {
  return (u32)(2 * BUMP++);
}

static Val hand_box(Val v) {
  u32 loc = hand_new();
  HEAP[loc + 0] = v;
  HEAP[loc + 1] = 0;
  return val_cell(loc);
}

static Val hand_get(Val v) {
  return box_get(v);
}

static Val hand_num(Val v) {
  return val_at(HEAP, v)[0];
}

// The parts of a pair that is one of many are shared.
static void hand_end(Val v, Val* a, Val* b, u32 f) {
  Val* cell = val_at(HEAP, v);
  *a = v & MANY && f & 1 ? val_dup(cell[0]) : cell[0];
  *b = v & MANY && f & 2 ? val_dup(cell[1]) : cell[1];
}

static void hand_free(Val v, u32 t) {
}

// The next run's cells are numbered from 0, its code is made again, and no
// page is hot.
static void heap_back(void) {
  BUMP      = HEAP_RUN / 2;
  for (u32 i = 0; i <= HOT; i++) {
    FLAGS[i < HOT ? RING[i] : 0] = 0;
    RING[i] = 0;
  }
  MADE++;
  HERE      = FROM;
  WAITS_LEN = 0;
}

// v under the n injections of w, which do not fit its word: innermost
// first, each full word boxed into a cell, taken as a pair's is.
static Val val_signs(Val v, u32 w, u32 n) {
  do {
    n--;
    v = val_wrap(v & FULL ? hand_box(v) : v, 1, w >> n & 1);
  } while (n);
  return v;
}

// The run's end at a value that the function whose name is at `name` has no
// arm for: n is twice that name's bytes, and 1 more under the sign +.
static void fun_halt(const char* name, u32 n) {
  fail(NULL, "%.*s has no arm for %c", (int)(n / 2), name, "-+"[n & 1]);
}

// The helpers, by number: plain C functions, as a door keeps the registers
// that C's functions do not.
static void* const HELPERS[HELPS] = {box_get, val_signs, fun_halt, cell_seen};

// Assembler
// =========

// The compiler's instructions are written in micro-operations, asm_*: each
// writes the machine code of one small step at HERE. An architecture is
// its registers and these functions, and nothing else knows it.
//
// A register is named by its role: A0 to A2 take a helper's arguments, and
// A0 its result; T0 and T1 are scratch, as the three are, and no helper
// keeps the five; FP is the frame, HP the heap, FL the fuel, BP the bump;
// ZR, as what a save writes, is 0. SR lists the REGS registers that hold
// slots: which slot each holds is the path's to say, but that a call finds
// its argument slots 1, 2, .. in the first of them. A micro-operation
// changes its d alone, but as said.
//
//   asm_mov(d, s)         d ← s
//   asm_imm(d, k)         d ← the number k
//   asm_load(d, b, i)     d ← word i of b
//   asm_save(s, b, i)     word i of b ← s
//   asm_load2(d, e, b)    d, e ← words 0, 1 of b
//   asm_save2(s, t, b)    words 0, 1 of b ← s, t
//   asm_shr(d, s, k)      d ← s >> k
//   asm_shr32(d, s, k)    d ← the low half of s, >> k
//   asm_shl32(d, s, k)    d ← the low half of s << k
//   asm_cell(d, v)        d ← where asm_load2 and asm_save2 find the
//                         cell whose value has the number v
//   asm_loc(d, s)         d ← the number in the value s: its bits 32 to 62
//   asm_many(r)           the value in r is one of many; T1 may be lost
//   asm_old(r)            a jump unless the value in r is the only
//                         reference to a fresh cell; no register changes
//                         that the read (asm_lone, asm_pair) does not take
//   asm_lone(r)           T0 ← the number in r, the only reference
//   asm_pair(r)           T0 ← asm_cell's of r, the only reference to a
//                         pair: its low half is UNIT
//   asm_cold(i)           a jump if the page's byte i is 0; i is lost
//   asm_here()            T1 ← an address, that asm_patch says
//   asm_enter()           the code of a cold read's entry, and its start,
//                         returned: T0 has the value's number, T1 where
//                         to go back; A1, A2 and T0 are lost
//   asm_add(d, s, k)      d ← s + k
//   asm_half(d, s)        d ← its high half, over the low half of s
//   asm_orl(d, s, k)      d ← d | s << k; with k, s is lost
//   asm_jump()            a jump; like every jump, it returns its site,
//   asm_jz(r, on)         if r is 0, or with `on` if it is not;
//   asm_jbit(r, bit, on)  if that bit of r is `on`;
//   asm_jcc(cond)         if the last comparison says cond (EQ, NE, HS,
//                         LO: its opposite is itself ^ 1)
//   asm_patch(site, to)   the jump at `site` goes to `to`,
//   asm_reach(site, to)   if it reaches it; else
//   asm_far(to, call)     is a jump there, or a call, in LONG bytes, with
//                         every register as it was: a jump's target may
//                         read any (the arm of a λ{} reads T0)
//   asm_cmp(a, b, k)      compares a and b (b = LIT: and the number k,
//                         A2 lost): held until an instruction says more
//   asm_sum(d, cond)      d ← -$, or +$ if the last comparison says cond,
//                         which it still says
//   asm_spend(k)          the fuel is k less: a jump if it had less
//   asm_num(n, d, x, y, k)  d ← the number of the operation n of OPRS, of
//                         x and y, or with y = LIT of x and the number k;
//                         A0, A2, T0 and T1 may be lost
//   asm_go(tree, call)    a jump to the node `tree`, or a call of it
//                         (BOOKED: to the Book's entry of that number)
//   asm_call(up, tree)    such a call, in a frame `up` slots up; A0 is
//                         its result, the slots' registers are lost
//   asm_ret()             the return, of A0
//   asm_tail(tree)        such a call that takes the frame
//   asm_help(k, link)     a call of the helper k: A0 to A2, T0 and T1 are
//                         lost, A0 is its result, and all else is kept;
//                         `link`: the frame has the return address
//   asm_doors()           the helpers' ways in (DOOR)
//   asm_entry()           the runs' code, and its start, returned: a C
//                         function of an address, which keeps C's
//                         registers, loads the run's, calls the code at
//                         that address in a frame 2 slots up the stack, on
//                         the value in the stack's word 1, saves the
//                         heap's state and the fuel, and returns the
//                         call's value. OUT is a run's end with no fuel
//                         left: the fuel it saves is all ones, more than
//                         any run's limit.
//   asm_leap()            the code, and its start, returned, of a C
//                         function of an argument, a function and a
//                         stack's top: it calls the function on the
//                         argument there, and comes back to its own stack
//
// A stub that comes back is entered by asm_jz or asm_jbit alone: what the
// last comparison says need not hold through it on every architecture.
// REACH is how far a jump's site may be from its target, and MOST the bytes
// of the longest stub. LONG = 0: this architecture's jumps reach the whole
// room; no slot is kept, and asm_far is never called. POOL is how far a call
// may be from its slot, on every architecture: one that keeps none (LONG = 0)
// makes islands of its stubs alone.
#ifndef POOL
#define POOL (48 << 20) // test/run.sh makes it small: islands and far jumps
#endif

// LIT, in place of an operation's second register: the number written.
enum { LIT = 255 };

static u32 asm_call_new(u32 site, u32 tree) {
  table(&CALLS, &L.calls_max, (u64)CALLS_LEN + 1, sizeof *CALLS);
  CALLS[CALLS_LEN++] = (Site){site, tree, 0};
  return site;
}

static void asm_state(void (*move)(u32, u32, u32), u32 fuel);

#if defined(__aarch64__)

enum { A0 = 0, A1 = 1, A2 = 2, T0 = 16, T1 = 17, FP = 19, HP = 20, FL = 21 };
enum { BP = 23, ZR = 31, REGS = 15 };
enum { REACH = 30000, MOST = 480, LONG = 12 };
enum { EQ, NE, HS, LO, GE = 10, FB = 22 };

static const u8 SR[REGS] = {9, 10, 11, 12, 13, 14, 15, 24, 25, 26, 3, 4, 5, 6, 7};

// x8 is the assembler's own: an offset or a number too big for its field,
// and where a far jump goes.
// x27 keeps the return address across a helper's call, x30.

static u32 asm_word(u32 w) {
  memcpy(CODE + HERE, &w, 4);
  HERE += 4;
  return HERE - 4;
}

// The instruction `op` of registers d, n and m.
static u32 asm_rrr(u32 op, u32 d, u32 n, u32 m) {
  return asm_word(op | m << 16 | n << 5 | d);
}

static void asm_mov(u32 d, u32 s) {
  if (d != s) {
    asm_rrr(0xAA0003E0, d, 0, s);
  }
}

static void asm_imm(u32 d, u64 k) {
  u32 op = 0xD2800000;
  for (u32 i = 0; i < 4; i++) {
    u32 part = k >> 16 * i & 0xFFFF;
    if (part || (i == 3 && op == 0xD2800000)) {
      asm_word(op | i << 21 | part << 5 | d);
      op = 0xF2800000;
    }
  }
}

// The load or the save `op` of r, at word i of b.
static void asm_mem(u32 op, u32 r, u32 b, u32 i) {
  if (i < 4096) {
    asm_word(op | i << 10 | b << 5 | r);
  } else {
    asm_imm(8, i);
    asm_rrr(op ^ 0x01207800, r, b, 8);
  }
}

static void asm_load(u32 d, u32 b, u32 i) {
  asm_mem(0xF9400000, d, b, i);
}

static void asm_save(u32 s, u32 b, u32 i) {
  asm_mem(0xF9000000, s, b, i);
}

static void asm_load2(u32 d, u32 e, u32 b) {
  asm_word(0xA9400000 | e << 10 | b << 5 | d);
}

static void asm_save2(u32 s, u32 t, u32 b) {
  asm_word(0xA9000000 | t << 10 | b << 5 | s);
}

static void asm_shr(u32 d, u32 s, u32 k) {
  asm_word(0xD340FC00 | k << 16 | s << 5 | d);
}

static void asm_shr32(u32 d, u32 s, u32 k) {
  asm_word(0x53007C00 | k << 16 | s << 5 | d);
}

static void asm_shl32(u32 d, u32 s, u32 k) {
  asm_word(0x53000000 | (-k & 31) << 16 | (31 - k) << 10 | s << 5 | d);
}

static void asm_cell(u32 d, u32 v) {
  asm_word(0x8B000000 | v << 16 | 4 << 10 | HP << 5 | d);
}

static void asm_loc(u32 d, u32 s) {
  asm_word(0xD360F800 | s << 5 | d);
}

static void asm_many(u32 r) {
  asm_word(0xB2410000 | r << 5 | r);
}

static void asm_add(u32 d, u32 s, int64_t k) {
  u32 op = k < 0 ? 0xD1000000 : 0x91000000;
  u64 n  = k < 0 ? -(u64)k : (u64)k;
  if (n >> 24) {
    asm_imm(8, n);
    asm_rrr(k < 0 ? 0xCB000000 : 0x8B000000, d, s, 8);
    return;
  }
  if (n >> 12) {
    asm_word(op | 1 << 22 | (u32)(n >> 12) << 10 | s << 5 | d);
    s = d;
  }
  if (n & 4095 || d != s) {
    asm_word(op | (u32)(n & 4095) << 10 | s << 5 | d);
  }
}

static void asm_half(u32 d, u32 s) {
  asm_word(0xB3407C00 | s << 5 | d);
}

static void asm_orl(u32 d, u32 s, u32 k) {
  asm_word(0xAA000000 | s << 16 | k << 10 | d << 5 | d);
}

static void asm_patch(u32 site, u32 to) {
  u32 w;
  memcpy(&w, CODE + site, 4);
  u32 wide = (w >> 26 & 31) == 5;
  u32 bits = wide ? 26 : (w >> 25 & 63) == 27 ? 14 : 19;
  u32 mask = (((u32)1 << bits) - 1) << (wide ? 0 : 5);
  int n    = (int)(to - site) / 4;
  if (n >> (bits - 1) != 0 && n >> (bits - 1) != -1) {
    fail(NULL, "a jump past its reach: code_far's bound is wrong");
  }
  w = (w & ~mask) | ((u32)n << (wide ? 0 : 5) & mask);
  memcpy(CODE + site, &w, 4);
}

// A jump goes straight as far as two POOLs: 96 MB of the 128 MB it reaches.
static u32 asm_reach(u32 site, u32 to) {
  return to - site + 2 * POOL < 4 * POOL;
}

static void asm_far(u32 to, u32 call) {
  u32 pages = (to >> 12) - (HERE >> 12);
  asm_word(0x90000000 | (pages & 3) << 29 | (pages >> 2 & 0x7FFFF) << 5 | 8);
  asm_add(8, 8, to & 4095);
  asm_word(call ? 0xD63F0100 : 0xD61F0100);
}

static u32 asm_jump(void) {
  return asm_word(0x14000000);
}

static u32 asm_jz(u32 r, u32 on) {
  return asm_word(0xB4000000 | on << 24 | r);
}

static u32 asm_jbit(u32 r, u32 bit, u32 on) {
  return asm_word(0x36000000 | on << 24 | bit >> 5 << 31 | (bit & 31) << 19 | r);
}

static u32 asm_jcc(u32 cond) {
  return asm_word(0x54000000 | cond);
}

static u32 asm_old(u32 r) {
  HELD_SLOT = 0;
  asm_word(0xEB80801F | r << 16 | BP << 5);
  return asm_jcc(GE);
}

static void asm_lone(u32 r) {
  asm_shr(T0, r, 32);
}

// T0 <- the address of the cell of the pair in r, the only reference: a
// pair's low half is UNIT, no bit of it comes down.
static void asm_pair(u32 r) {
  asm_word(0x8B807000 | r << 16 | HP << 5 | T0);
}

static u32 asm_cold(u32 i) {
  asm_word(0x38606800 | i << 16 | FB << 5 | i);
  return asm_jz(i, 0);
}

static u32 asm_here(void) {
  return asm_word(0x10000000 | T1);
}

// LEFT is COLD_WORK less, or the run is out of work (OUT); the page takes
// the place of the ring's oldest, whose byte goes (byte 0, if none); its
// own byte is set; and its cells are read, a word a line of 64 bytes. HOT
// is 256: the ring's count is at its word 256.
static u32 asm_enter(void) {
  u32 at = HERE;
  asm_imm(A1, (u64)&LEFT);
  asm_load(A2, A1, 0);
  asm_word(0xF1000042 | COLD_WORK << 10);
  asm_patch(asm_jcc(LO), OUT);
  asm_save(A2, A1, 0);
  asm_shr(T0, T0, __builtin_ctz(CELL_PAGE));
  asm_imm(A1, (u64)RING);
  asm_word(0xB9400000 | HOT << 10 | A1 << 5 | A2);
  asm_word(0x11000400 | A2 << 5 | 8);
  asm_word(0xB9000000 | HOT << 10 | A1 << 5 | 8);
  asm_word(0x92401C00 | A2 << 5 | A2);
  asm_word(0xB8607800 | A2 << 16 | A1 << 5 | 8);
  asm_word(0x38206800 | 8 << 16 | FB << 5 | ZR);
  asm_word(0xB8207800 | A2 << 16 | A1 << 5 | T0);
  asm_imm(8, 1);
  asm_word(0x38206800 | T0 << 16 | FB << 5 | 8);
  asm_word(0x8B003800 | T0 << 16 | HP << 5 | A1);
  asm_imm(A2, 2 * CELL_PAGE / 8);
  u32 loop = asm_word(0xF8440400 | A1 << 5 | 8);
  asm_word(0x71000400 | A2 << 5 | A2);
  asm_patch(asm_jcc(NE), loop);
  asm_word(0xD61F0000 | T1 << 5);
  return at;
}

static void asm_cmp(u32 a, u32 b, u64 k) {
  HELD_SLOT = 0;
  if (b == LIT && k < 4096) {
    asm_word(0xF100001F | (u32)k << 10 | a << 5);
    return;
  }
  if (b == LIT) {
    asm_imm(A2, k);
  }
  asm_rrr(0xEB000000, 31, a, b == LIT ? A2 : b);
}

static void asm_sum(u32 d, u32 cond) {
  asm_imm(d, 2);
  asm_word(0x9A800400 | d << 16 | (cond ^ 1) << 12 | d << 5 | d);
}

static u32 asm_spend(u32 k) {
  HELD_SLOT = 0;
  if (k < 4096) {
    asm_word(0xF1000000 | k << 10 | FL << 5 | FL);
  } else {
    asm_imm(8, k);
    asm_rrr(0xEB000000, FL, FL, 8);
  }
  return asm_jcc(LO);
}

// The processor's own division by 0 gives 0; a remainder by 0 and a shift
// by 64 or more are chosen to. A number written is part of the instruction
// of a sum, a difference, a shift, and a mask of one run of 1s.
static void asm_num(u32 n, u32 d, u32 x, u32 y, u64 k) {
  static const u32 code[] = {
    0x8B000000, 0xCB000000, 0x9BC07C00, 0x9B007C00, 0x9AC00800, 0,
    0x8A000000, 0xAA000000, 0xCA000000, 0x9AC02000, 0x9AC02400,
  };
  static const u32 mask[] = {0x92400000, 0xB2400000, 0xD2400000};
  u32 mod  = n == 5;
  u32 wide = n > 8;
  u32 low  = k ? (u32)__builtin_ctzll(k) : 0;
  u64 run  = k >> low;
  if (y == LIT && n < 2) {
    asm_add(d, x, n ? -(int64_t)k : (int64_t)k);
  } else if (y == LIT && wide && k > 63) {
    asm_imm(d, 0);
  } else if (y == LIT && wide && !k) {
    asm_mov(d, x);
  } else if (y == LIT && n == 9) {
    asm_word(0xD3400000 | (u32)(-k & 63) << 16 | (u32)(63 - k) << 10 | x << 5 | d);
  } else if (y == LIT && n == 10) {
    asm_shr(d, x, (u32)k);
  } else if (y == LIT && n > 5 && n < 9 && k + 1 > 1 && !(run & (run + 1))) {
    u32 ones = (u32)__builtin_popcountll(k);
    asm_word(mask[n - 6] | (-low & 63) << 16 | (ones - 1) << 10 | x << 5 | d);
  } else {
    if (y == LIT) {
      asm_imm(A2, k);
      y = A2;
    }
    if (mod || wide) {
      HELD_SLOT = 0;
      asm_word(0xF100001F | (wide ? 64 : 0) << 10 | y << 5);
    }
    if (mod) {
      asm_rrr(0x9AC00800, T0, x, y);
      asm_word(0x9B008000 | y << 16 | x << 10 | T0 << 5 | d);
    } else {
      asm_rrr(code[n], d, x, y);
    }
    if (mod || wide) {
      asm_word(0x9A800000 | 31 << 16 | (wide ? LO : NE) << 12 | d << 5 | d);
    }
  }
}

static void asm_go(u32 tree, u32 call) {
  asm_call_new(asm_word(call ? 0x94000000 : 0x14000000), tree);
}

// The frame's word 0 keeps a path's return address, from its first call on.
static void asm_call(u32 up, u32 tree) {
  if (!NOW.link) {
    asm_save(30, FP, 0);
  }
  NOW.link = 1;
  asm_add(FP, FP, 8 * (int64_t)up);
  asm_go(tree, 1);
  asm_add(FP, FP, -8 * (int64_t)up);
}

static void asm_ret(void) {
  if (NOW.link) {
    asm_load(30, FP, 0);
  }
  asm_word(0xD65F03C0);
}

static void asm_tail(u32 tree) {
  if (NOW.link) {
    asm_load(30, FP, 0);
  }
  asm_go(tree, 0);
}

// x27 keeps the return address around the call, if the frame has it not.
static void asm_help(u32 k, u32 link) {
  if (!link) {
    asm_mov(27, 30);
  }
  if (asm_reach(HERE, DOOR[k])) {
    asm_patch(asm_word(0x94000000), DOOR[k]);
  } else {
    asm_far(DOOR[k], 1);
  }
  if (!link) {
    asm_mov(30, 27);
  }
}

// Each door loads its helper's address, and goes to the trampoline, which
// keeps the return address, the comparison and the slots' registers on C's
// stack, hands the bump over in BUMP, and takes it back.
static void asm_doors(void) {
  u32 door = HERE;
  asm_word(0xD53B4200 | T1);
  asm_word(0xA9B70000 | T1 << 10 | 31 << 5 | 30);
  for (u32 i = 0; i < REGS; i++) {
    asm_save(SR[i], 31, 2 + i);
  }
  asm_state(asm_save, 0);
  asm_word(0xD63F0000 | T0 << 5);
  asm_state(asm_load, 0);
  for (u32 i = 0; i < REGS; i++) {
    asm_load(SR[i], 31, 2 + i);
  }
  asm_word(0xA8C90000 | T1 << 10 | 31 << 5 | 30);
  asm_word(0xD51B4200 | T1);
  asm_word(0xD65F03C0);
  for (u32 k = 0; k < HELPS; k++) {
    DOOR[k] = HERE;
    asm_imm(T0, (u64)HELPERS[k]);
    asm_patch(asm_jump(), door);
  }
}

static u32 asm_entry(void) {
  OUT = HERE;
  asm_imm(FL, ~(u64)0);
  u32 out   = asm_jump();
  u32 entry = asm_word(0xA9BA7BFD);
  for (u32 i = 0; i < 5; i++) {
    asm_word(0xA9000000 | (i + 1) << 16 | (20 + 2 * i) << 10 | 31 << 5 | (19 + 2 * i));
  }
  asm_imm(FP, (u64)FLOW);
  asm_imm(HP, (u64)HEAP - 16 * WINDOW);
  asm_imm(FB, (u64)FLAGS);
  asm_state(asm_load, 1);
  asm_load(SR[0], FP, 1);
  asm_add(FP, FP, 16);
  asm_word(0xD63F0000);
  asm_patch(out, HERE);
  asm_state(asm_save, 1);
  for (u32 i = 0; i < 5; i++) {
    asm_word(0xA9400000 | (i + 1) << 16 | (20 + 2 * i) << 10 | 31 << 5 | (19 + 2 * i));
  }
  asm_word(0xA8C67BFD);
  asm_word(0xD65F03C0);
  return entry;
}

static u32 asm_leap(void) {
  u32 leap = asm_word(0xA9BF7BFD);
  asm_word(0x910003FD);
  asm_word(0x9100005F);
  asm_word(0xD63F0020);
  asm_word(0x910003BF);
  asm_word(0xA8C17BFD);
  asm_word(0xD65F03C0);
  return leap;
}

#elif defined(__x86_64__)

// The frame is rsp: a call writes its return address in word 0 of the frame
// it runs in, and a return reads it there. Nothing else writes by rsp: a
// helper runs on C's stack, whose top waits in word 0 of the run's, which
// is no frame's, and a signal on its own (rooms). A0, T0 and T1 are rax,
// rdx and rcx, which the processor's own products, divisions and shifts
// take; A1 and A2 are rsi and rdi; the slots have the six left: rbx, rbp
// and r8 to r11 (no register is the assembler's own). A
// jump's site is where its code ends, and each reaches the whole
// room: no stub is too far (MOST), no island is made, no slot is kept
// (LONG), and asm_far is never called. An instruction's `op` is its last
// byte, and says whether 0x0F comes before it (ESC), and whether it is of
// low halves (LOW).
enum { A0 = 0, T1 = 1, T0 = 2, FP = 4, A1 = 6, A2 = 7, HP = 12, FL = 13 };
enum { BP = 15, ZR = 16, REGS = 6 };
enum { REACH = INT32_MAX, MOST = 0, LONG = 0 };
enum { LO = 2, HS, EQ, NE, GE = 13, FB = 14 };
enum { ESC = 0x100, LOW = 0x200 };

static const u8 SR[REGS] = {3, 5, 8, 9, 10, 11};

// The n bytes of `bytes`, the lowest first: where the next ones go.
static u32 asm_raw(u64 bytes, u32 n) {
  memcpy(CODE + HERE, &bytes, 8);
  return HERE += n;
}

// The instruction `op` of the registers r, i and b, and then its n bytes
// `rest`. All but a move and an address change what the last comparison
// says.
static void asm_op(u32 op, u32 r, u32 i, u32 b, u64 rest, u32 n) {
  u32 esc = op / ESC & 1;
  HELD_SLOT = (op & 0xF8) == 0x88 ? HELD_SLOT : 0;
  rest = rest << 8 | (op & 0xFF);
  rest = esc ? rest << 8 | 0x0F : rest;
  rest = rest << 8 | 0x40 | !(op & LOW) << 3 | r >> 3 << 2 | i >> 3 << 1 | b >> 3;
  asm_raw(rest, n + 2 + esc);
}

// The instruction `op` of the registers r and b, and then the n bytes of k.
static void asm_rrk(u32 op, u32 r, u32 b, u64 k, u32 n) {
  asm_op(op, r, 0, b, k << 8 | 0xC0 | (r & 7) << 3 | (b & 7), n + 1);
}

// The instruction `op` of the registers r and b.
static void asm_rr(u32 op, u32 r, u32 b) {
  asm_rrk(op, r, b, 0, 0);
}

// The instruction `op` of the register r and the memory at b + (i << n) + k
// (4, as i, is no register), in its shortest form.
static void asm_rm(u32 op, u32 r, u32 b, u32 i, u32 n, int32_t k) {
  u32 sib  = i != 4 || (b & 7) == 4;
  u32 size = !k && (b & 7) != 5 ? 0 : k == (int8_t)k ? 1 : 4;
  u64 rest = (u32)k;
  rest = sib ? rest << 8 | n << 6 | (i & 7) << 3 | (b & 7) : rest;
  rest = rest << 8 | (size + 1) / 2 << 6 | (r & 7) << 3 | (sib ? 4 : b & 7);
  asm_op(op, r, i, b, rest, 1 + sib + size);
}

// Whether k is its own low half's 64 bits with its sign: what an
// instruction can hold of a 64-bit number.
static u32 asm_fits(u64 k) {
  return k == (u64)(int32_t)k;
}

// d ← d `op` k, or d compared with k, for a k that fits: 0 +, 1 |, 4 &,
// 5 -, 6 ^, 7 the comparison
static void asm_alu(u32 op, u32 d, u64 k) {
  u32 far = k != (u64)(int8_t)k;
  asm_rrk(far ? 0x81 : 0x83, op, d, (u32)k, far ? 4 : 1);
}

static void asm_mov(u32 d, u32 s) {
  if (d != s) {
    asm_rr(0x8B, d, s);
  }
}

static void asm_imm(u32 d, u64 k) {
  asm_raw(0xB840 | !!(k >> 32) << 3 | d >> 3 | (d & 7) << 8, 2);
  asm_raw(k, k >> 32 ? 8 : 4);
}

static void asm_load(u32 d, u32 b, u32 i) {
  asm_rm(0x8B, d, b, 4, 0, 8 * i);
}

static void asm_save(u32 s, u32 b, u32 i) {
  asm_rm(s == ZR ? 0xC7 : 0x89, s & 15, b, 4, 0, 8 * i);
  asm_raw(0, s == ZR ? 4 : 0);
}

static void asm_load2(u32 d, u32 e, u32 b) {
  asm_rm(0x8B, d, HP, b, 3, 0);
  asm_rm(0x8B, e, HP, b, 3, 8);
}

static void asm_save2(u32 s, u32 t, u32 b) {
  asm_rm(0x89, s, HP, b, 3, 0);
  asm_rm(t == ZR ? 0xC7 : 0x89, t & 15, HP, b, 3, 8);
  asm_raw(0, t == ZR ? 4 : 0);
}

static void asm_shr(u32 d, u32 s, u32 k) {
  asm_mov(d, s);
  asm_rrk(0xC1, 5, d, k, 1);
}

static void asm_shr32(u32 d, u32 s, u32 k) {
  asm_mov(d, s);
  asm_rrk(0xC1 | LOW, 5, d, k, 1);
}

static void asm_shl32(u32 d, u32 s, u32 k) {
  asm_rr(0x8B | LOW, d, s);
  if (k) {
    asm_rrk(0xC1 | LOW, 4, d, k, 1);
  }
}

static void asm_cell(u32 d, u32 v) {
  asm_rm(0x8D, d, v, v, 0, 0);
}

static void asm_loc(u32 d, u32 s) {
  asm_rm(0x8D, d, s, s, 0, 0);
  asm_rrk(0xC1, 5, d, 33, 1);
}

// By `or`: a bit set by its number (bts) is two cycles late on Zen 4, on a
// shared part's way to its own read.
static void asm_many(u32 r) {
  asm_imm(T1, MANY);
  asm_rr(0x0B, r, T1);
}

// An address: it reaches 2^31 at a time.
static void asm_add(u32 d, u32 s, int64_t k) {
  for (; k != (int32_t)k; s = d) {
    int32_t part = k < 0 ? INT32_MIN : INT32_MAX;
    asm_rm(0x8D, d, s, 4, 0, part);
    k -= part;
  }
  if (k || d != s) {
    asm_rm(0x8D, d, s, 4, 0, (int32_t)k);
  }
}

// The low half of s comes in over d's high half; then the halves turn.
static void asm_half(u32 d, u32 s) {
  asm_rrk(0x1AC, s, d, 32, 1);
  asm_rrk(0xC1, 1, d, 32, 1);
}

static void asm_orl(u32 d, u32 s, u32 k) {
  if (k) {
    asm_rrk(0xC1, 4, s, k, 1);
  }
  asm_rr(0x0B, d, s);
}

static void asm_patch(u32 site, u32 to) {
  to -= site;
  memcpy(CODE + site - 4, &to, 4);
}

static u32 asm_reach(u32 site, u32 to) {
  return 1;
}

static void asm_far(u32 to, u32 call) {
}

static u32 asm_jump(void) {
  return asm_raw(0xE9, 5);
}

static u32 asm_jcc(u32 cond) {
  return asm_raw(0x800F | cond << 8, 6);
}

static u32 asm_old(u32 r) {
  asm_mov(T0, r);
  asm_rrk(0xC1, 7, T0, 32, 1);
  asm_rr(0x3B, BP, T0);
  return asm_jcc(GE);
}

// T0 has the number already: asm_old left it, and so does a stub.
static void asm_lone(u32 r) {
}

static void asm_pair(u32 r) {
  asm_cell(T0, T0);
}

static u32 asm_cold(u32 i) {
  asm_rm(0x80, 7, FB, i, 0, 0);
  asm_raw(0, 1);
  return asm_jcc(EQ);
}

static u32 asm_here(void) {
  return asm_raw(0x0D8D48, 7);
}

// LEFT is COLD_WORK less, or the run is out of work (OUT); the page takes
// the place of the ring's oldest, whose byte goes (byte 0, if none); its
// own byte is set; and its cells are read, a word a line of 64 bytes. HOT
// is 256: the ring's count is at its word 256.
static u32 asm_enter(void) {
  u32 at = HERE;
  asm_imm(A1, (u64)&LEFT);
  asm_raw(0x000001002E8148, 7);
  asm_patch(asm_jcc(LO), OUT);
  asm_rrk(0xC1, 5, T0, __builtin_ctz(CELL_PAGE), 1);
  asm_imm(A1, (u64)RING);
  asm_raw(0x00000400BE8B, 6);
  asm_raw(0x0000040086FF, 6);
  asm_raw(0x000000FFE781, 6);
  asm_raw(0xBE348D48, 4);
  asm_raw(0x3E8B, 2);
  asm_raw(0x003E04C641, 5);
  asm_raw(0x1689, 2);
  asm_raw(0x011604C641, 5);
  asm_rrk(0xC1, 4, T0, 14, 1);
  asm_rm(0x8D, A1, HP, T0, 0, 0);
  asm_imm(A2, 2 * CELL_PAGE / 8);
  u32 loop = HERE;
  asm_raw(0x0006F6, 3);
  asm_add(A1, A1, 64);
  asm_raw(0xCFFF, 2);
  asm_patch(asm_jcc(NE), loop);
  asm_raw(0xE1FF, 2);
  return at;
}

static u32 asm_jz(u32 r, u32 on) {
  asm_rr(0x85, r, r);
  return asm_jcc(EQ ^ on);
}

// A low half's bit is tested by its mask.
static u32 asm_jbit(u32 r, u32 bit, u32 on) {
  if (bit < 32) {
    asm_rrk(0xF7 | LOW, 0, r, (u32)1 << bit, 4);
    return asm_jcc(EQ ^ on);
  }
  asm_rrk(0x1BA, 4, r, bit, 1);
  return asm_jcc(HS ^ on);
}

static void asm_cmp(u32 a, u32 b, u64 k) {
  if (b == LIT && asm_fits(k)) {
    asm_alu(7, a, k);
    return;
  }
  if (b == LIT) {
    asm_imm(A2, k);
  }
  asm_rr(0x3B, a, b == LIT ? A2 : b);
}

static void asm_sum(u32 d, u32 cond) {
  asm_imm(d, 0);
  asm_rr(0x190 | cond, 0, d);
  asm_add(d, d, 2);
}

static u32 asm_spend(u32 k) {
  asm_alu(5, FL, k);
  return asm_jcc(LO);
}

// A k that fits goes in its instruction, but a product's high half's and a
// division's: any other is put in A2. A sum or a difference of k is an
// address; a shift by k is known here to be 64 or more; the low half is a
// move. A product's high half and a division's two results come in T0 and
// A0, and no division by 0 is done; a shift takes its count in T1, and one
// by 64 or more is chosen to give 0.
static void asm_num(u32 n, u32 d, u32 x, u32 y, u64 k) {
  static const u8 code[] = {0x03, 0x2B, 4, 0xAF, 6, 6, 0x23, 0x0B, 0x33, 4, 5};
  u32 fits = y == LIT && asm_fits(n == 1 ? -k : k);
  if (fits && n < 2) {
    asm_add(d, x, (int64_t)(n ? -k : k));
  } else if (y == LIT && n > 8 && k > 63) {
    asm_imm(d, 0);
  } else if (y == LIT && n > 8) {
    asm_mov(d, x);
    if (k) {
      asm_rrk(0xC1, code[n], d, k, 1);
    }
  } else if (y == LIT && n == 6 && k == (u32)-1) {
    asm_shl32(d, x, 0);
  } else if (fits && n == 3) {
    asm_rrk(0x69, d, x, (u32)k, 4);
  } else if (fits && n > 5) {
    asm_mov(d, x);
    asm_alu(code[n] >> 3, d, k);
  } else {
    if (y == LIT) {
      asm_imm(A2, k);
      y = A2;
    }
    if (n == 2 || n == 4 || n == 5) {
      u32 none = 0;
      if (n > 2) {
        asm_imm(A0, 0);
        asm_imm(T0, 0);
        none = asm_jz(y, 0);
      }
      asm_mov(A0, x);
      asm_rr(0xF7, code[n], y);
      if (none) {
        asm_patch(none, HERE);
      }
      asm_mov(d, n == 4 ? A0 : T0);
    } else if (n > 8) {
      asm_mov(T1, y);
      asm_mov(d, x);
      asm_rr(0xD3, code[n], d);
      asm_imm(T0, 0);
      asm_alu(7, T1, 64);
      asm_rr(0x143, d, T0);
    } else {
      if (d == y && d != x) {
        asm_mov(A0, y);
        y = A0;
      }
      asm_mov(d, x);
      asm_rr(code[n] | (n == 3) * ESC, d, y);
    }
  }
}

static void asm_go(u32 tree, u32 call) {
  asm_call_new(asm_raw(call ? 0xE8 : 0xE9, 5), tree);
}

// The processor's own call, from a word over the frame it runs in.
static void asm_call(u32 up, u32 tree) {
  asm_add(FP, FP, 8 * (int64_t)up + 8);
  asm_go(tree, 1);
  asm_add(FP, FP, -8 * (int64_t)up - 8);
}

static void asm_ret(void) {
  asm_raw(0xC3, 1);
}

static void asm_tail(u32 tree) {
  asm_go(tree, 0);
}

// The door comes back to the address in T1.
static void asm_help(u32 k, u32 link) {
  asm_raw(0x050D8D48, 7);
  asm_patch(asm_jump(), DOOR[k]);
}

// Each door takes C's stack for the frame, which it keeps there with the
// address to come back to and the slots' registers that C does not keep
// (r8 to r11: six words, and C's stack is whole 16 bytes at a call), hands
// the bump over in BUMP, calls its helper, and takes all back.
static void asm_doors(void) {
  for (u32 k = 0; k < HELPS; k++) {
    DOOR[k] = HERE;
    asm_imm(T0, (u64)FLOW);
    asm_load(T0, T0, 0);
    asm_rr(0x87, FP, T0);
    asm_raw(0x5241514150415152, 8);
    asm_raw(0x5341, 2);
    asm_mov(T0, A2);
    asm_mov(A2, A0);
    asm_state(asm_save, 0);
    asm_imm(A0, (u64)HELPERS[k]);
    asm_rr(0xFF, 2, A0);
    asm_state(asm_load, 0);
    asm_raw(0x584159415A415B41, 8);
    asm_raw(0xE1FF5C59, 4);
  }
}

// C's stack waits in word 0 of the run's.
static u32 asm_entry(void) {
  OUT = HERE;
  asm_imm(FL, ~(u64)0);
  u32 out   = asm_jump();
  u32 entry = asm_raw(0x5741554154415553, 8) - 8;
  asm_raw(0x505641, 3);
  asm_imm(T0, (u64)FLOW);
  asm_save(FP, T0, 0);
  asm_mov(FP, T0);
  asm_imm(HP, (u64)HEAP - 16 * WINDOW);
  asm_imm(FB, (u64)FLAGS);
  asm_state(asm_load, 1);
  asm_load(SR[0], FP, 1);
  asm_add(FP, FP, 24);
  asm_rr(0xFF, 2, A2);
  asm_add(FP, FP, -24);
  asm_patch(out, HERE);
  asm_state(asm_save, 1);
  asm_imm(T0, (u64)FLOW);
  asm_load(FP, T0, 0);
  asm_raw(0x5E4159, 3);
  asm_raw(0x5B5D5C415D415F41, 8);
  asm_raw(0xC3, 1);
  return entry;
}

static u32 asm_leap(void) {
  u32 leap = asm_raw(0xFFD48948E5894855, 8) - 8;
  asm_raw(0xC35DEC8948D6, 6);
  return leap;
}

#else
#error "nanobend compiles to arm64 and x86-64 only"
#endif

// The register of the bump is loaded from BUMP, or saved there, by `move`;
// with `fuel`, FUEL's too.
static void asm_state(void (*move)(u32, u32, u32), u32 fuel) {
  asm_imm(T1, (u64)&BUMP);
  move(BP, T1, 0);
  if (fuel) {
    asm_imm(T1, (u64)&FUEL);
    move(FL, T1, 0);
  }
}

// Path
// ====

// The registers of slots, as a mask.
#define ALL (((u32)1 << REGS) - 1)

// The register of the path p that holds slot s, by its place in SR, or
// REGS if none does.
static u32 path_find(u32 s) {
  u32 i = s < HINTS ? WHERE[s] : REGS;
  return i < REGS && !(NOW.free >> i & 1) && NOW.held[i] == s ? i : REGS;
}

// Register i holds slot s from now on.
static void path_hold(u32 i, u32 s) {
  NOW.held[i] = s;
  NOW.free   &= ~(1 << i);
  NOW.busy   |= 1 << i;
  WHERE[s]   = (u8)i;
}

// The path p is the one at hand again, after another's code: its slots
// are found in its registers.
static void path_mark(void) {
  for (u32 m = ALL & ~NOW.free; m; m &= m - 1) {
    WHERE[NOW.held[__builtin_ctz(m)]] = (u8)__builtin_ctz(m);
  }
}

// A register for slot s, which has none: the one of an argument of its
// number, if free, or the first free; else one that the instruction at
// hand does not use, from the hand on, whose slot goes to the frame if
// the frame has it not. REGS if there is none: the slot stays in the frame.
static u32 path_take(u32 s) {
  u32 idle = ALL & ~NOW.busy;
  u32 next = idle >> NOW.hand << NOW.hand;
  u32 i    = s <= REGS && NOW.free >> (s - 1) & 1 ? s - 1 : (u32)__builtin_ctz(NOW.free | 1 << REGS);
  if (s >= HINTS || (i == REGS && !idle)) {
    return REGS;
  }
  if (i == REGS) {
    i       = (u32)__builtin_ctz(next ? next : idle);
    NOW.hand = (i + 1) % REGS;
    if (NOW.dirty >> i & 1) {
      asm_save(SR[i], FP, NOW.held[i]);
      NOW.seen = NOW.held[i] > NOW.seen ? NOW.held[i] : NOW.seen;
    }
  }
  NOW.dirty &= ~(1 << i);
  path_hold(i, s);
  return i;
}

// Slot s is read no more: its register is free.
static void path_drop(u32 s) {
  u32 i = path_find(s);
  if (i < REGS) {
    NOW.free  |= 1 << i;
    NOW.dirty &= ~(1 << i);
  }
  HELD_SLOT = HELD_SLOT == s ? 0 : HELD_SLOT;
}

// The register to make slot s's next value in: its own, or tmp. The caller
// writes the register before anything reads the slot.
static u32 path_dst(u32 s, u32 tmp) {
  u32 i = path_find(s);
  i = i < REGS ? i : path_take(s);
  NOW.busy |= i < REGS ? 1 << i : 0;
  return i < REGS ? SR[i] : tmp;
}

// The register that holds slot s: its own, read from the frame if it had
// none, or tmp, if it can have none.
static u32 path_reg(u32 s, u32 tmp) {
  u32 had = path_find(s) < REGS;
  u32 r   = path_dst(s, tmp);
  if (!had) {
    asm_load(r, FP, s);
    NOW.seen = s > NOW.seen ? s : NOW.seen;
  }
  return r;
}

// Slot s becomes the value in r, which path_dst or path_reg gave for it:
// its own register, or else the frame gets it.
static void path_put(u32 s, u32 r) {
  u32 i = path_find(s);
  HELD_SLOT = HELD_SLOT == s ? 0 : HELD_SLOT;
  if (i < REGS) {
    asm_mov(SR[i], r);
    NOW.dirty |= 1 << i;
  } else {
    asm_save(r, FP, s);
    NOW.seen = s > NOW.seen ? s : NOW.seen;
  }
}

// Slot s becomes the value in r, any register.
static void path_set(u32 s, u32 r) {
  u32 d = path_dst(s, r);
  asm_mov(d, r);
  path_put(s, d);
}

// Slot d becomes slot s, which is read no more: its register goes over.
static void path_move(u32 d, u32 s) {
  u32 r    = path_reg(s, A0);
  u32 i    = path_find(s);
  u32 held = HELD_SLOT == s;
  path_drop(d);
  if (i < REGS && d < HINTS) {
    path_hold(i, d);
    NOW.dirty |= 1 << i;
  } else {
    path_set(d, r);
    path_drop(s);
  }
  HELD_SLOT = held ? d : HELD_SLOT;
}

// The path starts a function's code: its first n slots are in the first
// registers, as a call leaves its arguments, and the frame has none.
static void path_enter(u32 n) {
  NOW.free  = ALL;
  NOW.dirty = 0;
  for (u32 s = 1; s <= n && s <= REGS; s++) {
    path_hold(s - 1, s);
    NOW.dirty |= 1 << (s - 1);
  }
  NOW.busy = 0;
}

// The n slots from `up` + 1 on go where a call's arguments go: to the
// first registers, each from the register that holds it, or from the
// frame, as if all at once (a ring of registers turns through T0); and
// those past the registers, to the frame, with the slots under `up`, which
// a call's frame leaves to the caller.
static void path_args(u32 up, u32 n) {
  u32 from[16];
  u32 todo = 0;
  for (u32 m = ALL & ~NOW.free & NOW.dirty; m; m &= m - 1) {
    u32 i = (u32)__builtin_ctz(m);
    u32 s = NOW.held[i];
    if (s < up || (s > up + REGS && s <= up + n)) {
      asm_save(SR[i], FP, s);
    }
  }
  n = n < REGS ? n : REGS;
  for (u32 j = 0; j < n; j++) {
    from[j] = path_find(up + j + 1);
    todo   |= (u32)(from[j] != j) << j;
  }
  while (todo) {
    u32 read = 0;
    for (u32 m = todo; m; m &= m - 1) {
      u32 j = from[__builtin_ctz(m)];
      read |= j < REGS ? 1 << j : 0;
    }
    u32 can = todo & ~read;
    if (!can) {
      u32 j = (u32)__builtin_ctz(todo);
      asm_mov(T0, SR[j]);
      for (u32 k = 0; k < n; k++) {
        from[k] = from[k] == j ? REGS + 1 : from[k];
      }
    }
    for (u32 m = can; m; m &= m - 1) {
      u32 j = (u32)__builtin_ctz(m);
      if (from[j] == REGS) {
        asm_load(SR[j], FP, up + j + 1);
      } else {
        asm_mov(SR[j], from[j] > REGS ? T0 : SR[from[j]]);
      }
    }
    todo &= ~can;
  }
}

// Reads the stack as far as the path named it. A processor's code touches
// no slot but one that its path named, and comes here before each spend of
// work, call, return and halt: so, whichever slots its registers keep off
// the stack, a run that is out of stack is so on every processor, before
// it can end another way.
static void path_sync(void) {
  if (NOW.high > NOW.seen) {
    asm_load(T0, FP, NOW.high);
    NOW.seen = NOW.high;
  }
}

// A jump to `to`, however far.
static void code_go(u32 to) {
  if (asm_reach(HERE, to)) {
    asm_patch(asm_jump(), to);
  } else {
    asm_far(to, 0);
  }
}

// The LONG bytes kept at `at` become a jump to `to`.
static void code_land(u32 at, u32 to) {
  u32 here = HERE;
  HERE = at;
  code_go(to);
  HERE = here;
}

// A stub of the path p: the jump at `site` goes to it, and it comes back
// here, unless told where. The slot s that takes its result is dirty.
static Stub* stub_new(u32 site, u32 kind, u32 r, u32 s, u32 a, u32 b) {
  Stub* u = &STUBS[STUBS_LEN++];
  u32   i = path_find(s);
  *u = (Stub){site, HERE, kind, r, s, a, b, 0, 0, 0, NOW.link, NOW.high};
  NOW.dirty |= i < REGS ? 1 << i : 0;
  return u;
}

// The value in r is shared by one more: if it has a cell, it is one of
// many.
static void code_dup(u32 r) {
  asm_shr(T0, r, 32);
  u32 none = asm_jz(T0, 0);
  asm_many(r);
  asm_patch(none, HERE);
}

// T1 becomes the number, in a value, of a cell that nothing holds: the next
// of the bump.
static void path_new(void) {
  asm_add(T1, BP, WINDOW);
  asm_add(BP, BP, 1);
}

// A call of the helper k on the value in r, which its result takes.
static void code_help(u32 k, u32 r, u32 link) {
  asm_mov(A0, r);
  asm_help(k, link);
  asm_mov(r, A0);
}

// The run of the stub u spends KEPT_WORK, or is out of work: the stack read
// first, as path_sync does.
static void stub_pay(Stub* u) {
  asm_load(T0, FP, u->high);
  asm_shr(T0, FL, __builtin_ctz(KEPT_WORK));
  u32 paid = asm_jz(T0, 1);
  code_go(OUT);
  asm_patch(paid, HERE);
  asm_add(FL, FL, -KEPT_WORK);
}

// A cold read of the cell of the stub's value: the stack read first, then
// the page enters (asm_enter), which comes back here by T1.
static void code_cold(Stub* u) {
  asm_load(T0, FP, u->high);
  asm_loc(T0, u->r);
  u32 site = asm_here();
  code_go(ENTER);
  asm_patch(site, HERE);
}

// The stub's read of its pair, in the cell whose number T0 holds: the parts
// shared, if it is one of `many`, those that the types say; then back.
static void stub_load(Stub* u, u32 many) {
  asm_cell(A0, T0);
  asm_load2(u->x, u->y, A0);
  if (many && u->t & 1) {
    code_dup(u->x);
  }
  if (many && u->t & 2) {
    code_dup(u->y);
  }
  if (u->x == A1) {
    asm_save(A1, FP, u->a);
  }
  if (u->y == A2 && u->b) {
    asm_save(A2, FP, u->b);
  }
  asm_patch(asm_jump(), u->back);
}

// Emits the stub u. A helper's call, on r, with a chain's signs: its result
// goes to the slot s. Or the read of a cell that the written code left: a
// pair's, whose parts go to a and b, or a box's, by its helper. One of many
// and fresh, the pair is read here, its parts shared, those of t's bits,
// and its cell left as it is. Not fresh, its page's byte says: hot, one of
// many is read the same way, and the only reference goes back to the
// written code's read. Else it is a kept cell, whose byte is never set,
// read as one of many by a run that spends first; or a cold read: the page
// enters, and the byte is asked again. Both read the stack first, as
// path_sync does.
static void stub_emit(Stub* u) {
  u32 r    = u->r;
  u32 kept = 0;
  asm_patch(u->site, HERE);
  if (u->kind == STUB_OUT) {
    code_go(OUT);
    return;
  }
  if (u->kind == STUB_END || u->kind == HELP_BOX) {
    // T0 is the cell's number: one of many and fresh, a pair is read
    // here; else by its page's byte; then the only reference goes back
    // to the written code's read
    u32 box  = u->kind == HELP_BOX;
    u32 many = box || SHARED ? 0 : asm_jbit(r, 63, 1);
    // a file that copies no value with a cell tests for the only
    // reference first: its cell is old here
    if (many) {
      u32 warm = HERE;
      asm_shr(T1, r, 32 + __builtin_ctz(CELL_PAGE));
      u32 far = asm_cold(T1);
      asm_patch(asm_jump(), u->load);
      asm_patch(far, HERE);
      code_cold(u);
      asm_loc(T0, r);
      asm_patch(asm_jump(), warm);
      asm_patch(many, HERE);
    }
    asm_loc(T0, r);
    asm_cmp(BP, T0, 0);
    u32 old  = asm_jcc(GE);
    u32 join = HERE;
    if (box) {
      code_help(HELP_BOX, r, u->link);
      if (u->s && r == A0) {
        asm_save(A0, FP, u->s);
      }
      asm_patch(asm_jump(), u->back);
    } else {
      stub_load(u, 1);
    }
    asm_patch(old, HERE);
    u32 hot = HERE;
    asm_shr(T1, T0, __builtin_ctz(CELL_PAGE));
    u32 cold = asm_cold(T1);
    if (box) {
      asm_patch(asm_jump(), join);
    } else {
      if (!many) {
        asm_patch(asm_jbit(r, 63, 0), u->load);
      }
      stub_load(u, 1);
    }
    // a kept cell, whose byte is never set; or a cold read
    asm_patch(cold, HERE);
    kept = asm_jbit(r, 62, 0);
    code_cold(u);
    asm_loc(T0, r);
    asm_patch(asm_jump(), hot);
    asm_patch(kept, HERE);
    stub_pay(u);
    asm_loc(T0, r);
    asm_patch(asm_jump(), join);
    return;
  }
  asm_mov(A0, r);
  asm_imm(A1, u->a);
  asm_imm(A2, u->b);
  asm_help(u->kind, u->link);
  asm_mov(r, A0);
  if (u->s && r == A0) {
    asm_save(A0, FP, u->s);
  }
  asm_patch(asm_jump(), u->back);
}

// Emits the stubs that have no code yet: where no code runs into them.
static void stubs_emit(void) {
  for (u32 i = 0; i < STUBS_LEN; i++) {
    stub_emit(&STUBS[i]);
  }
  STUBS_LEN = 0;
}

// A jump to code not written yet, the innermost.
static void jump_new(u32 site) {
  table(&JUMPS, &L.jumps_max, (u64)JUMPS_LEN + 1, sizeof *JUMPS);
  JUMPS[JUMPS_LEN++] = (Jump){site, site};
}

// The innermost such jump lands here, where no comparison is held.
static void jump_land(void) {
  Jump j = JUMPS[--JUMPS_LEN];
  if (j.site == j.cond) {
    asm_patch(j.site, HERE);
  } else {
    code_land(j.site, HERE);
  }
  JUMPS_NEAR = JUMPS_NEAR > JUMPS_LEN ? JUMPS_LEN : JUMPS_NEAR;
  HELD_SLOT  = 0;
}

// Slot s becomes the pair of itself and slot d (none: 0, a number's box),
// under the chain w, in the cell at the word that T1 holds.
static void path_pair(u32 s, u32 d, u32 w) {
  u32 x = path_reg(s, A0);
  u32 y = d ? path_reg(d, A1) : ZR;
  asm_cell(T0, T1);
  asm_save2(x, y, T0);
  u32 r = path_dst(s, A0);
  asm_imm(r, w);
  asm_orl(r, T1, 32);
  path_put(s, r);
  path_drop(d);
}

// Takes apart the pair in slot s, for good, into the slots a and b (0:
// lost); `dups`: which of the parts (1, 2) a pair that is one of many
// shares, those whose types may have cells. The only reference to a fresh
// cell reads it here; any other leaves, by the one branch, to the stub. A
// number's cell is read so too (a is s, and no b): its low half is a
// chain's.
static void path_open(u32 s, u32 a, u32 b, u32 dups) {
  u32   r    = path_reg(s, A0);
  u32   x    = path_dst(a, A1);
  u32   y    = b ? path_dst(b, A2) : A2;
#ifdef TELL
  code_help(HELP_READ, r, NOW.link);
#endif
  // the only reference to a fresh cell reads it here: T0 is its number
  Stub* stub = stub_new(asm_old(r), STUB_END, r, 0, a, b);
  stub->x    = x;
  stub->y    = y;
  stub->t    = dups;
  stub->load = HERE;
  if (a == s && !b) {
    asm_lone(r);
    asm_cell(T0, T0);
  } else {
    asm_pair(r);
  }
  asm_load2(x, y, T0);
  if (a != s) {
    path_drop(s);
  }
  path_put(a, x);
  if (b) {
    path_put(b, y);
  }
  stub->back = HERE;
}

// Compiler
// ========

// The calls that have no slot yet get theirs here: LONG bytes each.
static void calls_pool(void) {
  for (; CALLS_POOLED < CALLS_LEN; CALLS_POOLED++) {
    CALLS[CALLS_POOLED].slot = HERE;
    HERE += LONG;
  }
}

// Jumps and stubs whose sites would no longer REACH the end of an island
// written after one more template (at most a jump, 2 stubs and 1,700
// bytes: less than a jump reaches past REACH) get an island here, which
// the code jumps over: a jump goes on from it, by LONG bytes kept for a
// jump as far as its target will be, and the stubs are in it. So do the
// calls that the code has gone a POOL from: their slots are in it. `far`
// counts all that the island would hold, and every template comes after
// a call of this one: no site is ever left past its reach.
static void code_far(void) {
  u32 pool = CALLS_POOLED < CALLS_LEN && HERE - CALLS[CALLS_POOLED].site > POOL;
  u32 kept = JUMPS_LEN - JUMPS_NEAR + (pool ? CALLS_LEN - CALLS_POOLED : 0);
  u32 far  = HERE + STUBS_LEN * MOST + kept * LONG - REACH;
  u32 stub = STUBS_LEN > MAX_STUBS / 4 ||
             (STUBS_LEN && (int)(far - STUBS[0].site) > 0);
  u32 over = 0;
  while (JUMPS_NEAR < JUMPS_LEN && (int)(far - JUMPS[JUMPS_NEAR].site) > 0) {
    over = over ?: asm_jump();
    asm_patch(JUMPS[JUMPS_NEAR].site, HERE);
    JUMPS[JUMPS_NEAR++].site = HERE;
    HERE += LONG;
  }
  if (over || stub || pool) {
    over = over ?: asm_jump();
    stubs_emit();
    if (pool) {
      calls_pool();
    }
    asm_patch(over, HERE);
  }
}

// Emits the instruction op of the path p: its machine code. No slot is
// GUARD - 1 words up its frame, or more: test/guard-*.nb. And the room's
// code is under CODE_MOST bytes: they are the processor's, so that limit
// is the machine's.
static void code_emit(u32 op, u32 a, u32 b, u32 c, u32 d, u32 e) {
  u32 code[5] = {op, a, b, c, d};
  u32 form    = op < OP_ADD ? 0 : (op - OP_ADD) % 3;
  u32 slots   = op < OP_ADD ? SLOTS[op] : form ? 3 : 7;
  u32 high    = NOW.high;
  if (HERE > CODE_MOST) {
    machine_die("out of memory");
  }
  for (u32 k = 1; k < 5; k++) {
    high = slots >> (k - 1) & 1 && code[k] > high ? code[k] : high;
  }
  if (high >= GUARD - 1) {
    fail(P, "the program is too big");
  }
  memcpy(LAST, code, sizeof code);
  CODE_LEN += 5;
  NOW.high   = high;
  NOW.busy   = 0;
  code_far();
  LAST_AT = HERE;
  switch (op) {
    case OP_MAT: {
      u32 r = path_reg(a, A0);
      if (HELD_SLOT == a) {
        asm_imm(T0, 1);
        jump_new(asm_jcc(HELD_COND ^ d));
      } else {
        asm_shr32(T0, r, 1);
        jump_new(asm_jbit(r, 0, !d));
      }
      break;
    }
    case OP_GET: {
      path_open(a, b, c, d);
      break;
    }
    case OP_INJ: {
      // a number under signs is boxed: the first word of a new cell
      if (TYPES[d].tag == U64) {
        path_new();
        path_pair(a, 0, b | 1 << c);
        break;
      }
      u32 r = path_reg(a, A0);
      asm_shr32(T0, r, 32 - c);
      u32 full = asm_jz(T0, 1);
      asm_shl32(T0, r, c);
      asm_add(T0, T0, b);
      asm_half(r, T0);
      path_put(a, r);
      stub_new(full, HELP_SIGN, r, a, b, c);
      break;
    }
    case OP_TUP: {
      path_new();
      path_pair(a, b, c);
      break;
    }
    case OP_MOV: {
      path_move(a, b);
      break;
    }
    case OP_CAL:
    case OP_TCL: {
      path_move(d, b);
      path_args(op == OP_CAL ? c : 0, e);
      path_sync();
      if (op == OP_TCL) {
        stub_new(asm_spend(c), STUB_OUT, 0, 0, 0, 0);
        asm_tail(a);
        break;
      }
      asm_call(c, a);
      path_enter(0);
      HELD_SLOT = 0;
      path_set(b, A0);
      break;
    }
    case OP_RET:
    case OP_RTO: {
      if (op == OP_RTO) {
        asm_imm(A0, a);
      } else {
        asm_mov(A0, path_reg(a, A0));
      }
      path_sync();
      stub_new(asm_spend(b), STUB_OUT, 0, 0, 0, 0);
      asm_ret();
      break;
    }
    case OP_PAY: {
      path_sync();
      stub_new(asm_spend(a), STUB_OUT, 0, 0, 0, 0);
      break;
    }
    case OP_HLT: {
      path_sync();
      stub_new(asm_spend(d), STUB_OUT, 0, 0, 0, 0);
      asm_imm(A0, a | (u64)b << 32);
      asm_imm(A1, c);
      asm_help(HELP_HALT, NOW.link);
      break;
    }
    case OP_DUP: {
      u32 r = path_reg(b, A0);
      if (CELLS(c)) {
        u32 i = path_find(b);
        code_dup(r);
        NOW.dirty |= i < REGS ? 1 << i : 0;
        if (i == REGS) {
          asm_save(r, FP, b);
        }
      }
      path_set(a, r);
      break;
    }
    case OP_ONE:
    case OP_LIT: {
      u32 r = path_dst(a, A0);
      asm_imm(r, b | (u64)c << 32);
      path_put(a, r);
      break;
    }
    default: {
      // an operation: of the numbers of two slots, or of a slot's and the
      // number written (form 1), or of that number and a slot's (form 2)
      u64 k = c | (u64)d << 32;
      u32 x = form == 2 ? A1 : path_reg(b, A1);
      u32 y = form == 0 ? path_reg(c, A2) : form == 2 ? path_reg(b, A2) : LIT;
      u32 r = path_dst(a, A0);
      if (form == 2) {
        asm_imm(A1, k);
      }
      if (op < OP_EQL) {
        asm_num((op - OP_ADD) / 3, r, x, y, k);
        path_put(a, r);
      } else {
        asm_cmp(x, y, k);
        asm_sum(r, op < OP_LTH ? EQ : LO);
        path_put(a, r);
        HELD_SLOT = a;
        HELD_COND = op < OP_LTH ? EQ : LO;
      }
      break;
    }
  }
}

// Marks the places of a function's argument that the tree t's λs meet,
// which take the things of `todo`, the first first: a place's node, or 0,
// a thing that is no place of the argument as written (a part of a pair
// that was read, what a λ{} uncovers under a sign). A node is an entry of
// LISTS: its marks (1: a λ! takes it apart; 2: a λ takes it whole; 4: a
// λ-x. erases it); its first part's node, once a λ! took it apart (the
// second is the next one); and that λ!. A missing arm has no walk: it asks
// nothing. A λ{} is walked into each arm, with the same list; the walk
// ends at a body, or when nothing is left to take.
static void head_marks(u32 t, u32 todo) {
  for (Term* m = &TERMS[t]; todo && m->tag >= LAM; m = &TERMS[m->a]) {
    u32 x = LISTS[todo].item;
    todo  = LISTS[todo].rest;
    if (m->tag == MAT) {
      todo = todo ? list_new(0, todo) : 0;
      for (u32 i = 0; i < 2 && todo; i++) {
        if (i ? m->b : m->a) {
          head_marks(i ? m->b : m->a, todo);
        }
      }
      return;
    }
    if (m->tag == GET) {
      u32 a = x ? LISTS[x].rest : 0;
      if (x && !a) {
        a = list_new(0, 0);
        list_new(0, 0);
        LISTS[x].rest = a;
        LISTS[x].size = (u32)(m - TERMS);
      }
      LISTS[x].item |= x != 0;
      todo = list_new(a, list_new(a ? a + 1 : 0, todo));
    } else if (x) {
      LISTS[x].item |= m->tag != LAM || m->b ? 2 : 4;
    }
  }
}

// The shape of the function whose tree is t: the places of its argument
// that one arm takes apart with a λ!, and that every other arm that
// reaches them takes apart too, erases (λ-x.) or is missing (head_marks);
// what is under a sign is no place of it, nor what is under a pair that an
// arm erases. So every arm meets each pair of the shape with one λ, a λ!
// or a λ-x., which counts 1: the reads of a call that hands nothing, and
// the slots of the parts, 2 a pair, are paid. It is a list in the order
// written (a pair, then its parts): a λ! that takes it for a pair of the
// shape, 0 for any other thing. A call of a function of the file whose
// argument writes a pair at every place of the shape hands exactly those
// pairs: they are not born, their λ!s read nothing, and an arm that erases
// one drops its parts. If one of them is not written, nothing is handed:
// every pair written is born, and the function reads the pairs of its
// shape, in this order, before anything else of its tree runs.
static u32 head_new(u32 t) {
  u32 root = list_new(0, 0);
  u32 back = 0;
  u32 head = 0;
  head_marks(t, list_new(root, 0));
  for (u32 todo = list_new(root, 0); todo;) {
    u32 x = LISTS[todo].item;
    u32 a = (LISTS[x].item & 3) == 1 ? LISTS[x].rest : 0;
    if (a && LISTS[x].item & 4) {
      LISTS[a].item = LISTS[a + 1].item = 2;
    }
    todo  = LISTS[todo].rest;
    back  = list_new(a ? LISTS[x].size : 0, back);
    todo  = a ? list_new(a, list_new(a + 1, todo)) : todo;
  }
  for (; back; back = LISTS[back].rest) {
    head = list_new(LISTS[back].item, head);
  }
  return head;
}

// Walks the shape of the function x (head_new), over its argument written
// at t (`text`), or over none. The argument's slot in the function's frame
// is 1, and the parts of the shape's k-th pair are in 2k + 2 and 2k + 3.
// at[] gets, in the order written, 0 for a pair of the shape and its slot
// for any other thing; of[], the pair's λ!, or with `text` each thing's
// term; pair[], the slot of each pair of the shape (at = NULL: none of the
// three). Returns the pairs of the shape; with `text`, 0 if one of them is
// not written as a pair: a walk that stops there is as long as what the
// argument writes.
static u32 head_walk(u32 x, u32 t, u32 text, u32* at, u32* of, u32* pair) {
  u32 todo = list_new(t, 0);
  u32 slot = list_new(1, 0);
  u32 n    = 0;
  u32 i    = 0;
  for (u32 h = FUNS[x].head; h; h = LISTS[h].rest, i++) {
    u32 a = LISTS[todo].item;
    u32 c = LISTS[slot].item;
    todo  = LISTS[todo].rest;
    slot  = LISTS[slot].rest;
    if (!LISTS[h].item) {
      if (at) {
        of[i] = a;
        at[i] = c;
      }
      continue;
    }
    if (text && TERMS[a].tag != TUP) {
      return 0;
    }
    if (at) {
      of[i]   = text ? a : LISTS[h].item;
      at[i]   = 0;
      pair[n] = c;
    }
    todo = list_new(text ? TERMS[a].a : 0, list_new(text ? TERMS[a].b : 0, todo));
    slot = list_new(2 * n + 2, list_new(2 * n + 3, slot));
    n++;
  }
  return n;
}

// A slot for a number: one that the path left (cell_list), or a new one.
static u32 path_slot(Path* p) {
  u32 c = LISTS[p->cell].item;
  p->cell = LISTS[p->cell].rest;
  return c ?: p->top++;
}

// Emits the move d ← s: counted as one instruction with the move before
// it, if that one is alone and after `first` (version A's count).
static void move_emit(u32 first, u32 d, u32 s) {
  u32 two = CODE_LEN > first && LAST[0] == OP_MOV;
  CODE_LEN -= 5 * two;
  code_emit(OP_MOV, d, s, 0, 0, 0);
  LAST[0] = two ? OP_END : OP_MOV;
}

// Emits the n moves from + i ← src[i], as if all at once, but the last,
// left for the call: its source at index 0, under the top, its slot returned.
// Each slot is read by one move at most (by[]): after a move whose slot none
// reads goes the move whose slot it read, and so on; then cycles are left:
// of each, a slot is saved aside, past every move's, and its reader reads
// it there. With no slot to change, the last move is of `from` to itself.
static u32 moves_emit(u32 from, u32* src, u32 n, Path* p) {
  u32 first = CODE_LEN;
  u32 d     = from;
  u32 s     = from;
  u32 by[n];
  for (u32 j = 0; j < n; j++) {
    by[j] = n;
  }
  for (u32 j = 0; j < n; j++) {
    if (src[j] - from < n && src[j] != from + j) {
      by[src[j] - from] = j;
    }
  }
  for (u32 i = 0; i < 2 * n; i++) {
    u32 j = i % n;
    if (by[j] < n) {
      if (i < n) {
        continue;
      }
      src[by[j]] = ++p->top;
      move_emit(first, src[by[j]], from + j);
      by[j] = n;
    }
    while (j < n && src[j] != from + j) {
      if (s != d) {
        move_emit(first, d, s);
      }
      d      = from + j;
      s      = src[j];
      src[j] = d;
      j      = s - from;
      if (j < n) {
        by[j] = n;
      }
    }
  }
  src[0] = s;
  p->top = s < from ? from : s + 1;
  return d;
}

// Lists the slot c, which nothing holds; but not one under the frame of
// the call whose arguments are written (p->way) over one in it: the first
// of the list are those in that frame's way (cells_drop).
static void cell_list(Path* p, u32 c) {
  if (c >= p->way || LISTS[p->cell].item < p->way) {
    p->cell = list_new(c, p->cell);
  }
}

// The list `cell` without its first slots, those from `from` on: a body's
// operations leave slots that nothing holds, and a call's frame runs over
// them. A last call's frame starts at 0: all of them. One that is not last
// starts at the path's top, which every slot was under when the call
// began: those in its way are listed since (from `mark` on), the first of
// the list (cell_list).
static u32 cells_drop(u32 cell, u32 from, u32 mark) {
  while (cell >= mark && LISTS[cell].item >= from) {
    cell = LISTS[cell].rest;
  }
  return cell;
}

// Opens the body t: gives the shared variables that it uses their counts,
// as checked (USES: a variable for one use is at its last where it is
// used, and has no count).
static void body_uses(u32 t) {
  for (u32 u = USES[t]; u; u = LISTS[u].rest) {
    Var* v = &VARS[LISTS[u].item];
    u       = LISTS[u].rest;
    v->uses = LISTS[u].item;
  }
}

static u32 call_emit(Term* m, Path* p, u32 last);
static u32 term_emit(u32 t, Path* p);

// Emits the operation m, and returns its result's slot (Numbers, above).
// A number written is the instruction's own operand (of two, the second).
// A variable is used when the operation runs, after the other operand's
// code; any other operand is built first, and taken. A number goes in the
// slot of the first operand taken, or else in one that the path left; a
// sum in a new slot. An operand taken is read no more, and the body's own
// leaves the path its slot.
static u32 opr_emit(Term* m, Path* p) {
  u32 s[2] = {0, 0};
  u32 k[2] = {0, 0}; // taken: a value (1), the body's own (2)
  u32 t[2] = {m->a, m->b};
  u32 lit  = TERMS[t[1]].tag == NUM ? 1 : TERMS[t[0]].tag == NUM ? 0 : 2;
  p->itrs += 1 + (lit < 2);
  for (u32 i = 0; i < 2; i++) {
    u32 tag = TERMS[t[i]].tag;
    if (i != lit && tag != VAR) {
      s[i] = term_emit(t[i], p);
      k[i] = tag == CAL ? 1 : 2;
    }
  }
  for (u32 i = 0; i < 2; i++) {
    if (TERMS[t[i]].tag == VAR) {
      Var* v = &VARS[TERMS[t[i]].x];
      s[i] = v->slot;
      k[i] = v->mark != ANY || !--v->uses;
      p->itrs += !k[i];
    }
  }
  u32 i = k[1] && (!k[0] || k[1] < k[0]);
  u32 c = m->x >= OP_EQL ? p->top++ : k[i] ? s[i] : path_slot(p);
  if (lit < 2) {
    code_emit(m->x + 2 - lit, c, s[!lit], TERMS[t[lit]].x, TERMS[t[lit]].b, 0);
  } else {
    code_emit(m->x, c, s[0], s[1], 0, 0);
  }
  for (u32 i = 0; i < 2; i++) {
    if (k[i] && s[i] != c) {
      path_drop(s[i]);
    }
    if (k[i] == 2 && s[i] != c) {
      cell_list(p, s[i]);
    }
  }
  return c;
}

// Emits the code that leaves t's value in a slot, which it returns: a
// variable's own at its last use, and that of a copy before; a
// constructor's first part's; one of a call's argument's; a number's cell's.
// The injections around t's core are a chain, which a `$` or a pair is
// born with, and anything else is wrapped in.
static u32 term_emit(u32 t, Path* p) {
  Term* m = &TERMS[t];
  u32   w = 0;
  u32   n = 0;
  u32   s;
  for (; m->tag == INJ && n < 16; m = &TERMS[m->a]) {
    w |= m->x << n++;
  }
  p->itrs += n;
  switch (m->tag) {
    case ONE: {
      code_emit(OP_ONE, p->top, w | 1 << n, 0, 0, 0);
      return p->top++;
    }
    case TUP: {
      // a pair is born after its parts, in the next cell
      p->itrs++;
      s = term_emit(m->a, p);
      u32 d = term_emit(m->b, p);
      code_emit(OP_TUP, s, d, w | 1 << n, 0, 0);
      return s;
    }
    case VAR: {
      s = VARS[m->x].slot;
      if (VARS[m->x].mark == ANY && --VARS[m->x].uses) {
        code_emit(OP_DUP, p->top, s, m->type, 0, 0);
        p->itrs++;
        s = p->top++;
      }
      break;
    }
    case INJ: {
      s = term_emit((u32)(m - TERMS), p);
      break;
    }
    case NUM: {
      s = path_slot(p);
      code_emit(OP_LIT, s, m->x, m->b, 0, 0);
      p->itrs++;
      break;
    }
    case OPR: {
      s = opr_emit(m, p);
      break;
    }
    default: {
      s = call_emit(m, p, 0);
      break;
    }
  }
  if (n) {
    code_emit(OP_INJ, s, w, n, m->type, 0);
  }
  return s;
}

// Emits the code of the tree t of f along p: each λ takes
// the value in the next slot; a λ! of slot 0 finds its pair apart. A
// λ{}'s "+:" arm that opens with a λ! comes first, where no jump is
// taken. A body's last call reuses the frame. With `plus`, t is the + arm
// of a λ{} that reads two signs.
static void tree_emit(u32 f, u32 t, Path p, u32 plus) {
  Term* m;
  u32   s;
  // the λs, λ()s and λ!s that open the tree, each over the next
  for (;; t = m->a, plus = 0) {
    m = &TERMS[t];
    s = LISTS[p.todo].item;
    ADDR[t] = HERE;
    if (m->tag < LAM || m->tag == MAT) {
      break;
    }
    p.todo = LISTS[p.todo].rest;
    p.itrs++;
    if (m->tag == LAM) {
      VARS[p.vars++] = (Var){m->x, m->type, m->b, 0, s, 0};
    }
    // A λ-x.'s value is read no more: of a pair handed apart (slot 0), the
    // parts, which come next.
    for (u32 left = m->tag == LAM && !m->b; left--;) {
      if (s) {
        path_drop(s);
      } else {
        left += 2;
      }
      if (left) {
        s      = LISTS[p.todo].item;
        p.todo = LISTS[p.todo].rest;
      }
    }
    // The parts of the pair in s come next, in two new slots, and s is
    // left to the path.
    if (m->tag == GET && s) {
      code_emit(OP_GET, s, p.top, p.top + 1, type_dups(m->type), 0);
      p.todo = list_new(p.top, list_new(p.top + 1, p.todo));
      p.cell = list_new(s, p.cell);
      p.top += 2;
    }
  }
  if (m->tag < LAM) {
    body_uses(t);
  }
  switch (m->tag) {
    case MAT: {
      Term* in     = &TERMS[m->b];
      u32   arm[2] = {m->a, m->b};
      u32   w      = in->tag == GET;
      u32   jumps  = JUMPS_LEN;
      // Version A reads the two signs of a + arm λ{} that matches s again
      // at once, that arm first, if it falls on - too and this is no such
      // λ{}'s + arm: the arms keep its order, which its counts follow.
      u32   two    = TERMS[arm[w]].tag != GET && in->tag == MAT &&
                     TERMS[in->b].tag != GET && !plus;
      w |= two;
      code_emit(OP_MAT, s, two, 0, w, m->type);
      p.itrs++;
      Regs at = NOW;
      for (u32 j = 0; j < 2; j++) {
        u32 i   = j ^ w;
        u32 tag = TERMS[arm[i]].tag;
        if (j) {
          NOW = at;
          path_mark();
        }
        if (j && JUMPS_LEN > jumps) {
          jump_land();
        }
        HELD_SLOT = 0;
        if (!arm[i]) {
          u64 name = (u64)NAMES[f].text;
          code_emit(OP_HLT, (u32)name, name >> 32, 2 * NAMES[f].size + i,
                    p.itrs, 0);
          continue;
        }
        // An arm that uses the value whole takes it without its sign: the
        // low half that the MAT left in T0; a number, out of its cell; a
        // sum left no sign there, out of its box. One that starts with a
        // λ-x. reads nothing: no cell, of the run or kept.
        u32 kind = TYPES[TERMS[arm[i]].type].tag;
        if (tag == LAM && !TERMS[arm[i]].b) {
        } else if (kind == U64) {
          path_open(s, s, 0, 0);
        } else if (tag == LAM || tag == MAT) {
          u32 r = path_reg(s, A0);
          asm_half(r, T0);
          path_put(s, r);
          if (kind == SUM) {
            asm_cmp(T0, LIT, 1);
            stub_new(asm_jcc(EQ), HELP_BOX, r, s, 0, 0);
          }
        }
        tree_emit(f, arm[i], p, two && !j);
      }
      break;
    }
    case CAL: {
      call_emit(m, &p, 1);
      break;
    }
    default: {
      u32  code = CODE_LEN;
      Regs at   = NOW;
      s = term_emit(t, &p);
      // a `$` under its signs, born by the body's last instruction, is
      // returned by it
      if (CODE_LEN > code && LAST[0] == OP_ONE && LAST[1] == s) {
        CODE_LEN -= 5;
        HERE      = LAST_AT;
        NOW       = at;
        path_mark();
        code_emit(OP_RTO, LAST[2], p.itrs, 0, 0, 0);
      } else {
        code_emit(OP_RET, s, p.itrs, 0, 0, 0);
      }
      break;
    }
  }
  stubs_emit();
}

// Emits the call m, and returns the slot of its result. A `last` call
// reuses the path's frame, and counts 0; any other is paid before it runs,
// and its frame runs over the slots that the path left. A call of a
// function of the file whose argument writes every pair of the function's
// shape hands the parts (head_new); any other argument goes whole, another
// file's function's always.
static u32 call_emit(Term* m, Path* p, u32 last) {
  u32 f    = m->x;
  u32 to   = FUNS[f].tree;
  u32 mark = last ? 1 : LISTS_LEN;
  u32 up   = last ? 0 : p->top++;
  u32 way  = p->way;
  p->way = way ?: up;
  u32 n    = 2 * head_walk(f, m->a, 1, NULL, NULL, NULL);
  u32 at[n + 1], of[n + 1], pair[n / 2 + 1], src[n + 1];
  at[0] = 1;
  of[0] = m->a;
  if (n) {
    head_walk(f, m->a, 1, at, of, pair);
  }
  // the pairs handed, the call itself
  p->itrs += n / 2 + !last;
  // a part goes to its slot of the frame; a slot that no part has stays
  for (u32 i = 0; i < n; i++) {
    src[i] = up + 1 + i;
  }
  for (u32 i = 0; i < n; i++) {
    if (at[i]) {
      src[at[i] - 1] = term_emit(of[i], p);
    }
  }
  // the last part is born in place; a constant has none
  p->top = p->top > up + n ? p->top : up + n + 1;
  src[at[n] - 1] = m->a ? term_emit(of[n], p) : p->top++;
  to      = n ? TERMS[to].a : to;
  p->cell = cells_drop(p->cell, p->way, mark);
  p->way  = way;
  u32 d = moves_emit(up + 1, src, n + 1, p);
  // The call is paid after its moves: by then the path named every slot
  // that the call's frame is under.
  if (!last) {
    code_emit(OP_PAY, p->itrs, 0, 0, 0, 0);
    p->itrs = 0;
  }
  // A function of another file is called by its number in the Book.
  u32 book = FUNS[f].book;
  code_emit(last ? OP_TCL : OP_CAL, book ? (book - 1) | BOOKED : to, src[0],
            last ? p->itrs : up, d, n + 1);
  return src[0];
}

// Emits the code of the function or constant x: the GETs of its shape, in
// the order written, then its tree's. The tree's address is that of the
// GETs; its first λ!'s tree is past them. It starts with its argument in
// slot 1's register, and no more of the stack touched; past the GETs, a
// call that hands the parts finds what the GETs leave: each part in its
// slot's register, and the stack touched up to the last.
static void fun_emit(u32 x) {
  u32  t    = FUNS[x].tree;
  u32  n    = LISTS[FUNS[x].head].size - 1;
  u32  at[n + 1], of[n + 1], pair[n / 2 + 1];
  Path p    = {0, 0, n + 2, 0, 0};
  u32  code = HERE;
  HELD_SLOT = 0;
  NOW       = (Regs){.high = 1, .seen = 1};
  path_enter(1);
  head_walk(x, 0, 0, at, of, pair);
  for (u32 i = 0, k = 0; i < n; i++) {
    if (!at[i]) {
      code_emit(OP_GET, pair[k], 2 * k + 2, 2 * k + 3, type_dups(TERMS[of[i]].type), 0);
      k++;
    }
  }
  // the slots of the pairs taken apart are left to the path, the first first
  for (u32 k = n / 2; k--;) {
    p.cell = list_new(pair[k], p.cell);
  }
  path_args(0, n + 1);
  path_enter(n + 1);
  path_sync();
  for (u32 i = n + 1; i--;) {
    p.todo = list_new(at[i], p.todo);
  }
  tree_emit(x, t, p, 0);
  ADDR[t] = code;
}

// Maps the room of code: it starts with the helpers' doors, the runs' entry
// and the leap.
static void room_new(void) {
  u8* room = mmap(NULL, CODE_SIZE, PROT_READ | PROT_WRITE | PROT_EXEC,
                  MAP_PRIVATE | MAP_ANON | MAP_JIT, -1, 0);
  if (room == MAP_FAILED) {
    machine_die("out of memory");
  }
  CODE = room;
  HERE = 0;
  JIT(0);
  asm_doors();
  ENTRY = CODE + asm_entry();
  LEAP  = CODE + asm_leap();
  ENTER = asm_enter();
  FROM  = HERE;
  JIT(1);
  FRESH(CODE, HERE);
}

// The call c lands at `to`: by its slot, if that is too far.
static void site_land(Site c, u32 to) {
  if (!asm_reach(c.site, to)) {
    code_land(c.slot, to);
    to = c.slot;
  }
  asm_patch(c.site, to);
}

// Emits the code of each definition of the file at hand, where the room's
// code ends: the thread writes there until its load ends (load_work). Then
// each call lands where the code of the node it enters starts, or waits if
// it is into the Book, and each entry gets where its function's code does.
static void file_emit(void) {
  JIT(0);
  for (u32 x = 1; x < NAMES_LEN; x++) {
    FUNS[x].head = FUNS[x].tree ? head_new(FUNS[x].tree) : 0;
  }
  // a name of another file's function has no tree here: no code
  for (u32 x = 1; x < NAMES_LEN; x++) {
    if (FUNS[x].tree) {
      fun_emit(x);
    }
  }
  calls_pool();
  for (u32 i = 0; i < CALLS_LEN; i++) {
    Site c = CALLS[i];
    if (c.tree & BOOKED) {
      table(&WAITS, &WAITS_MAX, (u64)WAITS_LEN + 1, sizeof *WAITS);
      WAITS[WAITS_LEN++] = c;
    } else {
      site_land(c, ADDR[c.tree]);
    }
  }
  for (u32 n = BOOK_BASE; n < BOOK_LEN; n++) {
    Def* d = &BOOK[n];
    if (!d->type) {
      d->code = CODE + ADDR[FUNS[name_id(d->name, d->size)].tree];
    }
  }
}

// Runs the function or constant whose code is at `code`, on the value in
// the stack's word 1, to its end: its value; or, if FUEL, the interactions
// left, ends first, no value, and FUEL all ones. The heap stays between
// runs: BUMP is its next fresh cell.
static Val code_run(u8* code) {
  return ((Val (*)(u8*))ENTRY)(code);
}

// Room
// ====

// A touch of memory that cannot be touched comes here. In a room of the
// run (its part of the heap, its stack), past what is open: the room opens
// up to the touch, by whole STEPs, for good, and the touch happens again.
// The stack never opens past FLOW_CAP bytes: a run's first touch of
// that byte, or past it, is the run out of stack, a verdict that hangs on
// the run alone: every processor's code has touched the stack as far as
// the path named it (path_sync) before it spends work, calls, returns or
// halts, and touches no further. If the rooms' open
// bytes would pass CAP, OVER says so: for the command, the run's end; for a
// library, whose rooms hold what its runs before left, the process's,
// since no run's verdict may hang on those. Anywhere else, the touch
// happens again, and the process crashes.
//
// The rooms of the kept cells (their part of the heap, their counts, the
// sizes, the free ones) open the same way, and are under no cap: they
// hold what the node kept, which is no run's.
//
// CAP_MOST is the most that a cap can be, and `nanobend FILE`'s: the room
// of the runs' part of the heap, less a page. Under a cap of C bytes,
// that part's open words, h, and the stack's, s, share it: h + s <= C / 8.
// A cell given was written, before the next one is given (code_fresh), and
// is whole in the part's open words: so the words given are h at most, the
// bump never passes the runs' part, and a run's memory ends by its cap
// alone.
#ifndef CAP_MOST
#define CAP_MOST (HEAP_SIZE / 2 * 8 - 16 * WINDOW - 16384)
#endif
_Static_assert(CAP_MOST / 8 < HEAP_SIZE - HEAP_RUN,
               "no run under the largest cap fills its part of the heap");
// The most bytes of stack that a library's run may open: 2^33, so a run
// that touches word 2^30 of its stack is out of stack, before the rooms'
// cap: its cells take 16 bytes a unit of work at most, and so does its
// stack, and 72 a byte of its files (measured, not proved); a run of 2^28
// work reaches neither. FLOW_CAP is the most that the runs of this process may: the
// command's has no cap of its own.
#ifndef FLOW_MOST
#define FLOW_MOST ((u64)1 << 33)
#endif
static u64  FLOW_CAP;
static u64  CAP;
static u64  STEP;
static u64  OPEN[6];
static void (*OVER)(void);

static void room_fault(int sig, siginfo_t* info, void* context) {
  char* room[6] = {(char*)(HEAP + HEAP_RUN), (char*)FLOW, (char*)HEAP,
                   (char*)cell_refs(0), (char*)FREE, (char*)SIZE};
  u64   size[6] = {HEAP_RUN * 8, CAP + GUARD * 8, HEAP_RUN * 8, HEAP_RUN * 2,
                   HEAP_RUN * 2, HEAP_RUN * 4};
  (void)context;
  if ((u64)((char*)info->si_addr - DEEP) < DEEP_SIZE) {
    machine_die("load stack");
  }
  for (int i = 0; i < 6; i++) {
    u64 at = (u64)((char*)info->si_addr - room[i]);
    if (at >= OPEN[i] && at < size[i]) {
      u64 open = (at / STEP + 1) * STEP;
      u64 all = OPEN[0] + OPEN[1];
      if (i == 1 && at >= FLOW_CAP) {
        fail(NULL, "out of stack");
      }
      open = i == 1 && open > FLOW_CAP ? FLOW_CAP : open;
      if (i < 2 && open - OPEN[i] + all > CAP) {
        OVER();
      }
      mprotect(room[i] + OPEN[i], open - OPEN[i], PROT_READ | PROT_WRITE);
      OPEN[i] = open;
      return;
    }
  }
  signal(sig, SIG_DFL);
}

// The rooms of a run, closed, under the cap (a step is its 1024th, in whole
// pages): `full` ends the run whose touch would pass it, or whose stack
// would pass `flow` bytes. They are one span of memory: the heap, the kept
// cells' counts, the free cells, the sizes; the loads' stack, open, over its
// closed span; and the runs' stack. The pages' bytes are a span of their
// own, open. A fault of the thread that runs is
// taken on a stack of its own: on x86-64 the processor's stack is the
// run's frame.
static void rooms(void (*full)(void), u64 flow) {
  static char      alt[1 << 16];
  struct sigaction act = {.sa_sigaction = room_fault,
                          .sa_flags     = SA_SIGINFO | SA_ONSTACK};
  sigaltstack(&(stack_t){.ss_sp = alt, .ss_size = sizeof alt}, NULL);
  CAP  = CAP_MOST & ~(u64)16383;
  STEP = (CAP >> 24 ?: 1) << 14;
  OVER = full;
  FLOW_CAP = flow;
  HEAP = mmap(NULL, 8 * (HEAP_SIZE + HEAP_RUN + CAP / 8 + GUARD)
                    + DEEP_SIZE + STACK_SIZE,
              PROT_NONE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, MAP_FD, 0);
  if (HEAP == MAP_FAILED) {
    machine_die("out of memory");
  }
  FLAGS = mmap(NULL, HEAP_SIZE / CELL_PAGE / 2, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, MAP_FD, 0);
  if (FLAGS == MAP_FAILED) {
    machine_die("out of memory");
  }
  FREE = (u32*)(HEAP + HEAP_SIZE + HEAP_RUN / 4);
  SIZE = (u64*)FREE + HEAP_RUN / 4;
  DEEP = (char*)(SIZE + HEAP_RUN / 2);
  FLOW = (Val*)(DEEP + DEEP_SIZE + STACK_SIZE);
  mprotect(DEEP + DEEP_SIZE, STACK_SIZE, PROT_READ | PROT_WRITE);
  sigaction(SIGSEGV, &act, NULL);
  sigaction(SIGBUS, &act, NULL);
}

// Runs work(arg) on the loads' stack: the same thread leaps there (LEAP: a
// room of code is mapped) and back. A fault there is taken on yet another
// stack (rooms' SA_ONSTACK): the load's own may have none left.
static void stack_run(void (*work)(void*), void* arg) {
  ((void (*)(void*, void (*)(void*), Val*))LEAP)(arg, work, FLOW);
}

// Library
// =======
//
// What a node asks of NanoBend: a Book that grows file by file and can go
// back (Mark), a body, a run under a count of work (fun_call), and, in
// keep.c, values made and read by hand, and values that outlive the runs,
// sized.

// The rooms passed their cap: the machine's limit, and no run's verdict.
// The process says so, and ends.
static void run_full(void) {
  machine_die("out of memory");
}

// A file kept: its text, where its entries and its types start, and the
// room that its code was last made in (MADE).
typedef struct {
  const char* text;
  u32         book;
  u32         types;
  u64         made;
} File;
static File* FILES;
static u32   FILES_LEN;
static u32   FILES_MAX;

// Where the Book stands: its types and its entries. Going back to a mark
// forgets the files kept after it.
typedef struct {
  u32 types;
  u32 book;
} Mark;

static Mark book_mark(void) {
  Mark m = {TYPES_LEN, BOOK_LEN};
  return m;
}

static void book_undo(Mark m) {
  TYPES_LEN = m.types;
  BOOK_LEN  = m.book;
  while (FILES_LEN && FILES[FILES_LEN - 1].book >= m.book) {
    FILES_LEN--;
  }
}

// Opens the rooms, and maps the room of code. The types' first room is the
// body's, for a type a byte of the longest file and two; the type of the
// numbers comes after it.
static void book_init(void) {
  rooms(run_full, FLOW_MOST);
  TYPES_LEN = FILE_MOST + 3;
  tables(TYPES_LEN + 1, 0, 0);
  type_num();
  room_new();
}

// A load parses, checks and emits a file. A node's verdicts and time must
// not hang on what it loaded before: a load starts from nothing
// (load_open), and leaves nothing of its own (load_shut). Nor may they hang
// on where the node's stack stands: a load runs on a stack of its own
// (stack_run). With `entry`, the file is the body: *entry gets where the
// code of its last definition is (NULL: none), and *last its name and its
// two types, which stand until the next body is loaded.
typedef struct {
  const char* text;
  u8**        entry;
  Def*        last;
  int         ok;
} Load;

static void load_work(void* arg) {
  Load* l = arg;
  if (!sigsetjmp(TRAP, 1)) {
    load_open(l->text, 0);
    L.loose     = l->entry != NULL;
    L.types_own = l->entry ? FILE_MOST + 2 : L.types_own;
    u32 last    = file_parse();
    file_check();
    file_emit();
    if (l->entry) {
      *l->entry = last ? CODE + ADDR[FUNS[last].tree] : NULL;
      *l->last  = (Def){NAMES[last].text, NAMES[last].size, 0,
                        FUNS[last].arg, FUNS[last].ret, 0};
    }
    l->ok = 1;
  }
  JIT(1);
}

static int load_run(const char* text, u8** entry, Def* last) {
  Load l = {text, entry, last, 0};
  TRAPPED = 1;
  stack_run(load_work, &l);
  TRAPPED = 0;
  load_shut();
  return l.ok;
}

// Loads the file `text` and keeps it: each of its definitions takes the
// Book's next number. The Book keeps its entries, its types, and its text,
// which must stay in memory, if it added an entry (a file that adds none
// leaves nothing); and no code: what this load wrote is forgotten. Returns
// 1; or 0, with why in WHY, and the Book as it was.
static int book_load(const char* text) {
  Mark m    = book_mark();
  u32  here = HERE;
  u32  wait = WAITS_LEN;
  int  ok   = load_run(text, NULL, NULL);
  HERE      = here;
  WAITS_LEN = wait;
  if (!ok) {
    book_undo(m);
  } else if (BOOK_LEN > m.book) {
    table(&FILES, &FILES_MAX, (u64)FILES_LEN + 1, sizeof *FILES);
    FILES[FILES_LEN++] = (File){text, m.book, m.types, 0};
  }
  return ok;
}

// Makes the code of the file of the Book's entry n, once a body: paid for
// first, REACH_WORK and REACH_BYTE a byte of its text, from FUEL; then the
// file loads again where its entries and types stand, the same ones.
// Returns 1; or 0, out of work (WHY), and no FUEL.
#define REACH_WORK ((u64)1 << 12)
#define REACH_BYTE ((u64)1 << 6)
static int file_reach(u32 n) {
  u32 lo = 0;
  for (u32 hi = FILES_LEN; hi - lo > 1;) {
    u32 mid = (lo + hi) / 2;
    *(FILES[mid].book > n ? &hi : &lo) = mid;
  }
  File* f    = &FILES[lo];
  u64   work = REACH_WORK + REACH_BYTE * strlen(f->text);
  u32   book = BOOK_LEN;
  u32   top  = TYPES_LEN;
  if (f->made == MADE) {
    return 1;
  }
  if (FUEL < work) {
    FUEL = 0;
    snprintf(WHY, sizeof WHY, "out of work");
    return 0;
  }
  FUEL     -= work;
  f->made   = MADE;
  BOOK_LEN  = f->book;
  TYPES_LEN = f->types;
  if (!load_run(f->text, NULL, NULL)) {
    machine_die(WHY);
  }
  BOOK_LEN  = book;
  TYPES_LEN = top;
  return 1;
}

// Reaches the file of each function that the code written since `here`
// calls (the calls waiting from `from` on), and those that theirs calls;
// then the calls land. As file_reach: after a 0 the code is not whole.
static int reach(u32 from, u32 here) {
  for (u32 i = from; i < WAITS_LEN; i++) {
    if (!file_reach(WAITS[i].tree & ~BOOKED)) {
      return 0;
    }
  }
  JIT(0);
  for (u32 i = from; i < WAITS_LEN; i++) {
    site_land(WAITS[i], (u32)(BOOK[WAITS[i].tree & ~BOOKED].code - CODE));
  }
  JIT(1);
  FRESH(CODE + here, HERE - here);
  return 1;
}

// Loads the file `text` as the body, in place of the one before: the one
// file that is not kept, and takes no number. Its code goes where the
// room's ends, then that of the files it reaches, paid for from FUEL (the
// body's own load is not). Returns 1, with *entry and *last; or 0, with
// why in WHY.
static int body_load(const char* text, u8** entry, Def* last) {
  u32 top   = TYPES_LEN;
  u32 from  = WAITS_LEN;
  u32 here  = HERE;
  TYPES_LEN = 1;
  int ok    = load_run(text, entry, last);
  TYPES_LEN = top;
  return ok && reach(from, here);
}

// Makes the code of the Book's entry n and of all that it calls (as
// reach), and returns where it starts; or NULL, out of work (WHY), and no
// FUEL. An entry has no address but this one: none without its code.
static u8* def_code(u32 n) {
  u32 from = WAITS_LEN;
  u32 here = HERE;
  return file_reach(n) && reach(from, here) ? BOOK[n].code : NULL;
}

// Runs the function whose code is at `code` (def_code, or the body's
// entry) on arg, which it takes, while FUEL lasts: 1, with its value in
// *out; or 0 if it fails: out of work, out of stack, or no arm (WHY says),
// and then no FUEL is left. These are a run's three verdicts, and each hangs
// on the run alone. After a 0 the heap is not sound until heap_back forgets
// the run's cells.
static int fun_call(u8* code, Val arg, Val* out) {
  volatile int ok   = 0;
  u64          fuel = FUEL;
  snprintf(WHY, sizeof WHY, "out of work");
  TRAPPED = 1;
  if (!sigsetjmp(TRAP, 1)) {
    FLOW[1] = arg;
    *out    = code_run(code);
    ok      = FUEL <= fuel;
  }
  FUEL    = ok ? FUEL : 0;
  TRAPPED = 0;
  return ok;
}
