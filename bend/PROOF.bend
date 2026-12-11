# Proof
# =====
#
# The proofs of LAWS.bend, each under its law's name, after the lemmas it
# stands on.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./sign.bend as sign
import ./tx.bend as tx
import ./block.bend as block
import ./nanobend.bend as nanobend
import ./vm.bend as vm
import ./state.bend as state
import ./exec.bend as exec
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./http.bend as http
import ./LAWS.bend as laws

# Equal
# -----

# A proof is used once: this gives it twice, to what follows from the two.
def Equal.twice(-A: Type, -a: A, -b: A, -R: Type, e: {a == b : A}) -> (
  ({a == b : A} -> {a == b : A} -> R) ->
  R
):
  %e : (({a == _ : A} -> {a == _ : A} -> R) -> R)
  k => k({==})({==})

# What holds of a holds of b, which is a.
def Equal.move(
  -A: Type, -P: A -> Type, -a: A, -b: A, e: {a == b : A}, h: P(a)
) -> P(b):
  %e : P(_)
  h

# Two pairs that are one have the same parts: what follows from the two
# follows.
def Pair.same(-A: Type, -B: Type, -a: A, -b: B, -c: A, -d: B, -R: Type) -> (
  {(a, b) == (c, d) : A & B} ->
  ({a == c : A} -> {b == d : B} -> R) ->
  R
):
  -P = A & B
  -x = {(a, b) : P}
  -y = {(c, d) : P}
  e => k => Equal.twice(P, x, y, R, e)(
    f => g => k(Equal.cong(P, A, p => Pair.fst(A, B, p), x, y, f))(
      Equal.cong(P, B, p => Pair.snd(A, B, p), x, y, g)
    )
  )

# Bool
# ----

# False is not True.
def Bool.clash(e: {False{} == True{} : Bool}) -> Empty:
  %e : Bool.pick(Type, _, Empty, Unit)
  Unit{}

# What holds of both branches holds of the Bool.if of them.
def Bool.if_both(
  -A: Type,
  c: Bool,
  -a: Unit -> A,
  -b: Unit -> A,
  -P: A -> Type,
  x: P(a(Unit{})),
  y: P(b(Unit{}))
) -> P(word.Bool.if(A, c, a, b)):
  match c:
    case True{}:
      x
    case False{}:
      y

# If both are True, each is: what follows from the two follows.
def Bool.and_both(p: Bool, -q: Bool, -R: Type) -> (
  {Bool.and(p, q) == True{} : Bool} ->
  ({p == True{} : Bool} -> {q == True{} : Bool} -> R) ->
  R
):
  match p:
    case False{}:
      e => k => Empty.absurd(R, Bool.clash(e))
    case True{}:
      e => k => k({==})(e)

# Result
# ------

# Unit where r failed, Empty where it is Done.
def Result.failed(a, b, -E: Kind(a), -A: Kind(b), r: Result<a, b, E, A>) ->
  Type:
  match r:
    case Fail{e}:
      Unit
    case Done{x}:
      Empty

# What failed is not Done.
def Result.clash(
  -a: Quant,
  -b: Quant,
  -E: Kind(a),
  -A: Kind(b),
  -w: E,
  -x: A,
  e: {Fail{w} == Done{x} : Result<a, b, E, A>}
) -> Empty:
  %e : Result.failed(a, b, E, A, _)
  Unit{}

# Nat
# ---

# The number before n, and 0 before 0.
def Nat.pred(n: Nat) -> Nat:
  match n:
    case 0n:
      0n
    case 1n+p:
      p

# Half of n, rounded down.
def Nat.half(n: Nat) -> Nat:
  match n:
    case 0n:
      0n
    case 1n:
      0n
    case 2n+p:
      1n+Nat.half(p)

# Whether n is twice some number.
def Nat.even(n: Nat) -> Bool:
  match n:
    case 0n:
      True{}
    case 1n:
      False{}
    case 2n+p:
      Nat.even(p)

# The numbers after x and y are one only if x and y are.
def Nat.succ_same(-x: Nat, -y: Nat, e: {1n+x == 1n+y : Nat}) -> {x == y : Nat}:
  Equal.cong(Nat, Nat, z => Nat.pred(z), 1n+x, 1n+y, e)

# Half of twice n is n.
def Nat.half_double(n: Nat) -> {Nat.half(Nat.double(n)) == n : Nat}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      -x = Nat.half(Nat.double(p))
      Equal.cong(Nat, Nat, z => 1n+z, x, p, Nat.half_double(p))

# Twice n is even.
def Nat.even_double(n: Nat) -> {Nat.even(Nat.double(n)) == True{} : Bool}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      Nat.even_double(p)

# The number after twice n is not even.
def Nat.odd_double(n: Nat) -> {Nat.even(1n+Nat.double(n)) == False{} : Bool}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      Nat.odd_double(p)

# Twice x and twice y are one only if x and y are.
def Nat.double_same(
  +x: Nat,
  +y: Nat,
  e: {Nat.double(x) == Nat.double(y) : Nat}
) -> {x == y : Nat}:
  -a = Nat.double(x)
  -b = Nat.double(y)
  f = Equal.cong(Nat, Nat, z => Nat.half(z), a, b, e)
  %Nat.half_double(y) : {x == _ : Nat}
  %Nat.half_double(x) : {_ == Nat.half(b) : Nat}
  f

# No number is twice x and the number after twice y.
def Nat.double_clash(
  +x: Nat,
  +y: Nat,
  e: {Nat.double(x) == 1n+Nat.double(y) : Nat}
) -> Empty:
  -a = Nat.double(x)
  -b = {1n+Nat.double(y) : Nat}
  f = Equal.cong(Nat, Bool, z => Nat.even(z), a, b, e)
  g = Equal.sym(Bool, Nat.even(a), Nat.even(b), f)
  h = Equal.sym(Bool, Nat.even(b), False{}, Nat.odd_double(y))
  %Nat.even_double(x) : Bool.pick(Type, _, Empty, Unit)
  %g : Bool.pick(Type, _, Empty, Unit)
  %h : Bool.pick(Type, _, Empty, Unit)
  Unit{}

# a plus the number after b is the number after a plus b.
def Nat.add_succ(a: Nat, -b: Nat) -> {
  Nat.add(a, 1n+b) == 1n+Nat.add(a, b) : Nat
}:
  match a:
    case 0n:
      {==}
    case 1n+p:
      %Nat.add_succ(p, b) : {1n+Nat.add(p, 1n+b) == 1n+_ : Nat}
      {==}

# Twice a plus twice b is twice their sum.
def Nat.double_add(a: Nat, -b: Nat) -> {
  Nat.add(Nat.double(a), Nat.double(b)) == Nat.double(Nat.add(a, b)) : Nat
}:
  match a:
    case 0n:
      {==}
    case 1n+p:
      -x = Nat.add(Nat.double(p), Nat.double(b))
      -y = Nat.double(Nat.add(p, b))
      Equal.cong(Nat, Nat, z => 2n+z, x, y, Nat.double_add(p, b))

# What is at most u is at most the number after u.
def Nat.le_succ(s: Nat, u: Nat) -> (
  {Nat.is_le(s, u) == True{} : Bool} ->
  {Nat.is_le(s, 1n+u) == True{} : Bool}
):
  match s u:
    case 0n u:
      e => {==}
    case 1n+p 0n:
      e => Empty.absurd({Nat.is_le(p, 0n) == True{} : Bool}, Bool.clash(e))
    case 1n+p 1n+q:
      e => Nat.le_succ(p, q)(e)

# What is at most t is at most k more than t.
def Nat.le_add(+k: Nat, +s: Nat, +t: Nat) -> (
  {Nat.is_le(s, t) == True{} : Bool} ->
  {Nat.is_le(s, Nat.add(k, t)) == True{} : Bool}
):
  match k:
    case 0n:
      e => e
    case 1n+p:
      e => Nat.le_succ(s, Nat.add(p, t))(Nat.le_add(p, s, t)(e))

# If x is at most y and s at most t, x + s is at most y + t.
def Nat.le_sum(x: Nat, y: Nat, +s: Nat, +t: Nat) -> (
  {Nat.is_le(x, y) == True{} : Bool} ->
  {Nat.is_le(s, t) == True{} : Bool} ->
  {Nat.is_le(Nat.add(x, s), Nat.add(y, t)) == True{} : Bool}
):
  match x y:
    case 0n 0n:
      e => f => f
    case 0n 1n+q:
      e => f => Nat.le_add(1n+q, s, t)(f)
    case 1n+p 0n:
      -T = {Nat.is_le(1n+Nat.add(p, s), t) == True{} : Bool}
      e => f => Empty.absurd(T, Bool.clash(e))
    case 1n+p 1n+q:
      e => f => Nat.le_sum(p, q, s, t)(e)(f)

# No number that is more than t is at most t.
def Nat.le_past(+k: Nat, t: Nat) -> (
  {Nat.is_le(1n+Nat.add(k, t), t) == True{} : Bool} ->
  Empty
):
  match t:
    case 0n:
      e => Bool.clash(e)
    case 1n+p:
      e => Nat.le_past(k, p)(
        %Nat.add_succ(k, p) : {Nat.is_le(_, p) == True{} : Bool}
        e
      )

# Two sums that are one, each part of the first at most its part of the
# other, have the same parts: what follows from the two follows.
def Nat.sum_same(x: Nat, y: Nat, -s: Nat, +t: Nat, -R: Type) -> (
  {Nat.is_le(x, y) == True{} : Bool} ->
  {Nat.is_le(s, t) == True{} : Bool} ->
  {Nat.add(x, s) == Nat.add(y, t) : Nat} ->
  ({x == y : Nat} -> {s == t : Nat} -> R) ->
  R
):
  match x y:
    case 0n 0n:
      e => f => g => k => k({==})(g)
    case 0n 1n+q:
      e => f => g => k => Empty.absurd(R, Nat.le_past(q, t)(
        %g : {Nat.is_le(_, t) == True{} : Bool}
        f
      ))
    case 1n+p 0n:
      e => f => g => k => Empty.absurd(R, Bool.clash(e))
    case 1n+p 1n+q:
      -a = Nat.add(p, s)
      -b = Nat.add(q, t)
      e => f => g => k =>
        Nat.sum_same(p, q, s, t, R)(e)(f)(Nat.succ_same(a, b, g))(
          h => k(Equal.cong(Nat, Nat, z => 1n+z, p, q, h))
        )

# Two numbers that Nat.is_eq says are equal are one number.
def Nat.eq_same(a: Nat, b: Nat) -> (
  {Nat.is_eq(a, b) == True{} : Bool} ->
  {a == b : Nat}
):
  match a b:
    case 0n 0n:
      e => {==}
    case 0n 1n+q:
      e => Empty.absurd({0n == 1n+q : Nat}, Bool.clash(e))
    case 1n+p 0n:
      e => Empty.absurd({1n+p == 0n : Nat}, Bool.clash(e))
    case 1n+p 1n+q:
      e => Equal.cong(Nat, Nat, z => 1n+z, p, q, Nat.eq_same(p, q)(e))

# A number is at most itself.
def Nat.le_refl(a: Nat) -> {Nat.is_le(a, a) == True{} : Bool}:
  match a:
    case 0n:
      {==}
    case 1n+p:
      Nat.le_refl(p)

# A number is at most itself and more.
def Nat.le_grow(a: Nat, b: Nat) -> {
  Nat.is_le(a, Nat.add(a, b)) == True{} : Bool
}:
  match a b:
    case 0n 0n:
      {==}
    case 0n 1n+q:
      {==}
    case 1n+p b:
      Nat.le_grow(p, b)

# What is at most b, which is at most c, is at most c.
def Nat.le_trans(a: Nat, b: Nat, c: Nat) -> (
  {Nat.is_le(a, b) == True{} : Bool} ->
  {Nat.is_le(b, c) == True{} : Bool} ->
  {Nat.is_le(a, c) == True{} : Bool}
):
  match a b c:
    case 0n b 0n:
      e => f => {==}
    case 0n b 1n+r:
      e => f => {==}
    case 1n+p 0n c:
      -T = {Nat.is_le(1n+p, c) == True{} : Bool}
      e => f => Empty.absurd(T, Bool.clash(e))
    case 1n+p 1n+q 0n:
      -T = {False{} == True{} : Bool}
      e => f => Empty.absurd(T, Bool.clash(f))
    case 1n+p 1n+q 1n+r:
      e => f => Nat.le_trans(p, q, r)(e)(f)

# Word
# ----

# The most that n bits hold: 2^n - 1.
def Word.most(n: Nat) -> Nat:
  match n:
    case 0n:
      0n
    case 1n+p:
      1n+Nat.double(Word.most(p))

# A word and the word of its bits turned sum to the most there is.
def Word.not_sum(+n: Nat, +w: Word(n)) -> {
  Nat.add(Word.to_nat(n, w), Word.to_nat(n, Word.not(n, w)))
  == Word.most(n)
  : Nat
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match w:
        case WCon{False{}, t}:
          +a = Word.to_nat(p, t)
          -b = Word.to_nat(p, Word.not(p, t))
          -c = Nat.double(a)
          -d = Nat.double(b)
          %Word.not_sum(p, t) : {Nat.add(c, 1n+d) == 1n+Nat.double(_) : Nat}
          %Nat.double_add(a, b) : {Nat.add(c, 1n+d) == 1n+_ : Nat}
          Nat.add_succ(Nat.double(a), d)
        case WCon{True{}, t}:
          +a = Word.to_nat(p, t)
          -b = Word.to_nat(p, Word.not(p, t))
          -c = Nat.double(a)
          -d = Nat.double(b)
          %Word.not_sum(p, t) : {1n+Nat.add(c, d) == 1n+Nat.double(_) : Nat}
          %Nat.double_add(a, b) : {1n+Nat.add(c, d) == 1n+_ : Nat}
          {==}

# Two words of the same number are one word.
def Word.to_nat_same(+n: Nat, +a: Word(n), +b: Word(n)) -> (
  {Word.to_nat(n, a) == Word.to_nat(n, b) : Nat} ->
  {a == b : Word(n)}
):
  match n:
    case 0n:
      match a b:
        case WNil{} WNil{}:
          e => {==}
    case 1n+p:
      match a b:
        case WCon{False{}, s} WCon{False{}, t}:
          +x = Word.to_nat(p, s)
          +y = Word.to_nat(p, t)
          e => Equal.cong(
            Word(p),
            Word(1n+p),
            z => WCon{False{}, z},
            s,
            t,
            Word.to_nat_same(p, s, t)(Nat.double_same(x, y, e))
          )
        case WCon{False{}, s} WCon{True{}, t}:
          +x = Word.to_nat(p, s)
          +y = Word.to_nat(p, t)
          -T = {WCon{False{}, s} == WCon{True{}, t} : Word(1n+p)}
          e => Empty.absurd(T, Nat.double_clash(x, y, e))
        case WCon{True{}, s} WCon{False{}, t}:
          +x = Word.to_nat(p, s)
          +y = Word.to_nat(p, t)
          -c = {1n+Nat.double(x) : Nat}
          -d = Nat.double(y)
          -T = {WCon{True{}, s} == WCon{False{}, t} : Word(1n+p)}
          e => Empty.absurd(T, Nat.double_clash(y, x, Equal.sym(Nat, c, d, e)))
        case WCon{True{}, s} WCon{True{}, t}:
          +x = Word.to_nat(p, s)
          +y = Word.to_nat(p, t)
          -c = Nat.double(x)
          -d = Nat.double(y)
          e => Equal.cong(
            Word(p),
            Word(1n+p),
            z => WCon{True{}, z},
            s,
            t,
            Word.to_nat_same(p, s, t)(
              Nat.double_same(x, y, Nat.succ_same(c, d, e))
            )
          )

def Word.head_join(n: Nat, -m: Nat, a: Word(n), -b: Word(m)) -> {
  word.Word.head(n, m, word.Word.join(n, m, a, b)) == a : Word(n)
}:
  match n:
    case 0n:
      match a:
        case WNil{}:
          {==}
    case 1n+p:
      match a:
        case WCon{h, t}:
          -x = word.Word.head(p, m, word.Word.join(p, m, t, b))
          Equal.cong(
            Word(p),
            Word(1n+p),
            y => WCon{h, y},
            x,
            t,
            Word.head_join(p, m, t, b)
          )

def Word.tail_join(n: Nat, -m: Nat, a: Word(n), -b: Word(m)) -> {
  word.Word.tail(n, m, word.Word.join(n, m, a, b)) == b : Word(m)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a:
        case WCon{h, t}:
          Word.tail_join(p, m, t, b)

def Word.join_split(n: Nat, -m: Nat, w: Word(Nat.add(n, m))) -> {
  word.Word.join(n, m, word.Word.head(n, m, w), word.Word.tail(n, m, w))
  == w
  : Word(Nat.add(n, m))
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match w:
        case WCon{h, t}:
          -a = word.Word.head(p, m, t)
          -b = word.Word.tail(p, m, t)
          -x = word.Word.join(p, m, a, b)
          -T = Word(Nat.add(p, m))
          Equal.cong(
            T,
            Word(1n+Nat.add(p, m)),
            y => WCon{h, y},
            x,
            t,
            Word.join_split(p, m, t)
          )

def Word.bytes_back(n: Nat, +w: Word(Nat.mul(n, 8n))) -> {
  word.Word.from_bytes(n, word.Word.bytes(n, w)) == w : Word(Nat.mul(n, 8n))
}:
  match n:
    case 0n:
      match w:
        case WNil{}:
          {==}
    case 1n+p:
      -m = Nat.mul(p, 8n)
      -h = word.Word.head(8n, m, w)
      +t = word.Word.tail(8n, m, w)
      -x = word.Word.from_bytes(p, word.Word.bytes(p, t))
      -T = Word(Nat.add(8n, m))
      e = Equal.cong(
        Word(m),
        T,
        y => word.Word.join(8n, m, h, y),
        x,
        t,
        Word.bytes_back(p, t)
      )
      Equal.trans(
        T,
        word.Word.join(8n, m, h, x),
        word.Word.join(8n, m, h, t),
        w,
        e,
        Word.join_split(8n, m, w)
      )

# The bytes of the word of n bytes are those bytes.
def Word.from_back(+n: Nat, +v: word.Vec(word.Byte, n)) -> {
  word.Word.bytes(n, word.Word.from_bytes(n, v)) == v : word.Vec(word.Byte, n)
}:
  match n:
    case 0n:
      match v:
        case Unit{}:
          {==}
    case 1n+p:
      (b, t) = v
      word.Byte{w} = b
      -V = word.Vec(word.Byte, 1n+p)
      -m = Nat.mul(p, 8n)
      -x = word.Word.from_bytes(p, t)
      -j = word.Word.join(8n, m, w, x)
      -h = {word.Byte{word.Word.head(8n, m, j)} : word.Byte}
      -i = word.Word.tail(8n, m, j)
      -c = word.Word.bytes(p, i)
      -g = {word.Byte{w} : word.Byte}
      %Word.from_back(p, t) : {(h, c) == (g, _) : V}
      %Word.tail_join(8n, m, w, x) : {(h, c) == (g, word.Word.bytes(p, _)) : V}
      %Word.head_join(8n, m, w, x) : {(h, c) == (word.Byte{_}, c) : V}
      {==}

def U32.bytes_back(x: U32) -> {
  word.U32.from_bytes(word.U32.bytes(x)) == x : U32
}:
  match x:
    case U32{w}:
      -v = word.Word.from_bytes(4n, word.Word.bytes(4n, w))
      Equal.cong(Word(32n), U32, y => U32{y}, v, w, Word.bytes_back(4n, w))

# A number of 14 at the most is the number that its U32 holds.
def U32.few_back(n: Nat) -> (
  {Nat.is_le(n, 14n) == True{} : Bool} ->
  {U32.to_nat(U32.from_nat(n)) == n : Nat}
):
  match n:
    case 0n:
      e => {==}
    case 1n:
      e => {==}
    case 2n:
      e => {==}
    case 3n:
      e => {==}
    case 4n:
      e => {==}
    case 5n:
      e => {==}
    case 6n:
      e => {==}
    case 7n:
      e => {==}
    case 8n:
      e => {==}
    case 9n:
      e => {==}
    case 10n:
      e => {==}
    case 11n:
      e => {==}
    case 12n:
      e => {==}
    case 13n:
      e => {==}
    case 14n:
      e => {==}
    case 15n+p:
      -T = {U32.to_nat(U32.from_nat(15n+p)) == 15n+p : Nat}
      e => Empty.absurd(T, Bool.clash(e))

# If the bits after two bits compare c, and all compare equal, the two
# bits are one and the bits after compare equal: what follows from the
# two follows.
def Word.cmp_fin_same(c: Cmp, x: Bool, y: Bool, -R: Type) -> (
  {Cmp.is_eq(Word.cmp.fin(x, y, c)) == True{} : Bool} ->
  ({x == y : Bool} -> {Cmp.is_eq(c) == True{} : Bool} -> R) ->
  R
):
  match c x y:
    case LT{} x y:
      e => k => Empty.absurd(R, Bool.clash(e))
    case GT{} x y:
      e => k => Empty.absurd(R, Bool.clash(e))
    case EQ{} False{} False{}:
      e => k => k({==})({==})
    case EQ{} False{} True{}:
      e => k => Empty.absurd(R, Bool.clash(e))
    case EQ{} True{} False{}:
      e => k => Empty.absurd(R, Bool.clash(e))
    case EQ{} True{} True{}:
      e => k => k({==})({==})

# Two words that compare equal are one word.
def Word.cmp_same(+n: Nat, +a: Word(n), +b: Word(n)) -> (
  {Cmp.is_eq(Word.cmp(n, a, b)) == True{} : Bool} ->
  {a == b : Word(n)}
):
  match n:
    case 0n:
      match a b:
        case WNil{} WNil{}:
          e => {==}
    case 1n+p:
      match a b:
        case WCon{x, s} WCon{y, t}:
          -W = Word(1n+p)
          -G = {WCon{x, s} == WCon{y, t} : W}
          e => Word.cmp_fin_same(Word.cmp(p, s, t), x, y, G)(e)(
            f => g =>
              %Word.cmp_same(p, s, t)(g) : {WCon{x, s} == WCon{y, _} : W}
              %f : {WCon{x, s} == WCon{_, s} : W}
              {==}
          )

# Two U32 that U32.is_eq says are equal are one.
def U32.eq_same(+a: U32, +b: U32) -> (
  {U32.is_eq(a, b) == True{} : Bool} ->
  {a == b : U32}
):
  match a b:
    case U32{x} U32{y}:
      -W = Word(32n)
      e => Equal.cong(W, U32, z => U32{z}, x, y, Word.cmp_same(32n, x, y)(e))

# Two U32 of the same number are one.
def U32.to_nat_same(+a: U32, +b: U32) -> (
  {U32.to_nat(a) == U32.to_nat(b) : Nat} ->
  {a == b : U32}
):
  match a b:
    case U32{x} U32{y}:
      -W = Word(32n)
      e => Equal.cong(W, U32, z => U32{z}, x, y, Word.to_nat_same(32n, x, y)(e))

# Vec
# ---

def Vec.head_join(
  -A: Data,
  n: Nat,
  -m: Nat,
  a: word.Vec(A, n),
  -b: word.Vec(A, m)
) -> {
  word.Vec.head(A, n, m, word.Vec.join(A, n, m, a, b)) == a : word.Vec(A, n)
}:
  match n:
    case 0n:
      match a:
        case Unit{}:
          {==}
    case 1n+p:
      (h, t) = a
      -x = word.Vec.head(A, p, m, word.Vec.join(A, p, m, t, b))
      Equal.cong(
        word.Vec(A, p),
        word.Vec(A, 1n+p),
        y => (h, y),
        x,
        t,
        Vec.head_join(A, p, m, t, b)
      )

def Vec.tail_join(
  -A: Data,
  n: Nat,
  -m: Nat,
  a: word.Vec(A, n),
  -b: word.Vec(A, m)
) -> {
  word.Vec.tail(A, n, m, word.Vec.join(A, n, m, a, b)) == b : word.Vec(A, m)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      (h, t) = a
      Vec.tail_join(A, p, m, t, b)

# The first n of n + m things, then the m others, are all of them.
def Vec.join_split(
  -A: Data,
  n: Nat,
  -m: Nat,
  v: word.Vec(A, Nat.add(n, m))
) -> {
  word.Vec.join(A, n, m, word.Vec.head(A, n, m, v), word.Vec.tail(A, n, m, v))
  == v
  : word.Vec(A, Nat.add(n, m))
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      (h, t) = v
      -T = word.Vec(A, Nat.add(p, m))
      -a = word.Vec.head(A, p, m, t)
      -b = word.Vec.tail(A, p, m, t)
      -x = word.Vec.join(A, p, m, a, b)
      Equal.cong(
        T,
        word.Vec(A, 1n+Nat.add(p, m)),
        y => (h, y),
        x,
        t,
        Vec.join_split(A, p, m, t)
      )

# U64
# ---

def U64.same(
  -a: U32,
  -b: U32,
  -c: U32,
  -d: U32,
  e: {a == c : U32},
  f: {b == d : U32}
) -> {word.U64{a, b} == word.U64{c, d} : word.U64}:
  %e : {word.U64{a, b} == word.U64{_, d} : word.U64}
  %f : {word.U64{a, b} == word.U64{a, _} : word.U64}
  {==}

def U64.bytes_back(x: word.U64) -> {
  word.U64.from_bytes(word.U64.bytes(x)) == x : word.U64
}:
  match x:
    case word.U64{+a, +b}:
      -B = word.Byte
      -V = word.Vec(B, 4n)
      -v = word.Vec.join(B, 4n, 4n, word.U32.bytes(a), word.U32.bytes(b))
      -h = word.Vec.head(B, 4n, 4n, v)
      -t = word.Vec.tail(B, 4n, 4n, v)
      e = Vec.head_join(B, 4n, 4n, word.U32.bytes(a), word.U32.bytes(b))
      f = Vec.tail_join(B, 4n, 4n, word.U32.bytes(a), word.U32.bytes(b))
      e = Equal.cong(
        V,
        U32,
        y => word.U32.from_bytes(y),
        h,
        word.U32.bytes(a),
        e
      )
      f = Equal.cong(
        V,
        U32,
        y => word.U32.from_bytes(y),
        t,
        word.U32.bytes(b),
        f
      )
      e = Equal.trans(
        U32,
        word.U32.from_bytes(h),
        word.U32.from_bytes(word.U32.bytes(a)),
        a,
        e,
        U32.bytes_back(a)
      )
      f = Equal.trans(
        U32,
        word.U32.from_bytes(t),
        word.U32.from_bytes(word.U32.bytes(b)),
        b,
        f,
        U32.bytes_back(b)
      )
      U64.same(word.U32.from_bytes(h), word.U32.from_bytes(t), a, b, e, f)

# The bytes of the number of 8 bytes are those bytes.
def U64.from_back(+v: word.Vec(word.Byte, 8n)) -> {
  word.U64.bytes(word.U64.from_bytes(v)) == v : word.Vec(word.Byte, 8n)
}:
  -B = word.Byte
  -V = word.Vec(B, 8n)
  -W = word.Vec(B, 4n)
  +h = word.Vec.head(B, 4n, 4n, v)
  +t = word.Vec.tail(B, 4n, 4n, v)
  -x = word.U32.bytes(word.U32.from_bytes(h))
  -y = word.U32.bytes(word.U32.from_bytes(t))
  -j = {a => b => word.Vec.join(B, 4n, 4n, a, b) : W -> W -> V}
  %Vec.join_split(B, 4n, 4n, v) : {j(x, y) == _ : V}
  %Word.from_back(4n, h) : {j(x, y) == j(_, t) : V}
  %Word.from_back(4n, t) : {j(x, y) == j(x, _) : V}
  {==}

# Word: sums
# ----------

# The sum of two words, after the carry k.
def Word.sum(n: Nat, a: Word(n), b: Word(n), k: Bool) -> Word(n):
  Word.adc(n, a, b, False{}, k)

# Two words that are one are one after the same bit.
def Word.con_same(
  -p: Nat,
  -h: Bool,
  -x: Word(p),
  -y: Word(p),
  e: {x == y : Word(p)}
) -> {WCon{h, x} == WCon{h, y} : Word(1n+p)}:
  Equal.cong(Word(p), Word(1n+p), w => WCon{h, w}, x, y, e)

# Two sums of p bits that are one for every carry are one after any bit
# and carry `sk`.
def Word.adc.same(
  -p: Nat,
  -at: Word(p),
  -bt: Word(p),
  -f: Bool,
  -ct: Word(p),
  -dt: Word(p),
  -g: Bool,
  sk: Bool & Bool,
  ih: @k: Bool -> {
    Word.adc(p, at, bt, f, k) == Word.adc(p, ct, dt, g, k) : Word(p)
  }
) -> {
  Word.adc.con(p, at, bt, f, sk) == Word.adc.con(p, ct, dt, g, sk)
  : Word(1n+p)
}:
  (s, k) = sk
  -x = Word.adc(p, at, bt, f, k)
  -y = Word.adc(p, ct, dt, g, k)
  Word.con_same(p, s, x, y, ih(k))

# A subtraction is the sum with the bits turned.
def Word.sub_not(n: Nat, a: Word(n), b: Word(n), k: Bool) -> {
  Word.sum(n, a, Word.not(n, b), k) == Word.adc(n, a, b, True{}, k) : Word(n)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a b:
        case WCon{ab, at} WCon{bb, bt}:
          Word.adc.same(
            p,
            at,
            Word.not(p, bt),
            False{},
            at,
            bt,
            True{},
            Bool.full_add(ab, Bool.not(bb), k),
            k => Word.sub_not(p, at, bt, k)
          )

# The carry out of the sum of two words, after the carry k.
def Word.carry(n: Nat, a: Word(n), b: Word(n), k: Bool) -> Bool:
  match n:
    case 0n:
      k
    case 1n+p:
      match a b:
        case WCon{ab, at} WCon{bb, bt}:
          sk = Bool.full_add(ab, bb, k)
          Word.carry(p, at, bt, Pair.snd(Bool, Bool, sk))

# The sum of two words joined is the sums of their parts, joined: the
# second after the carry out of the first.
def Word.sum_join.con(
  -p: Nat,
  -m: Nat,
  -at: Word(p),
  -b: Word(m),
  -ct: Word(p),
  -d: Word(m),
  sk: Bool & Bool,
  ih: @k: Bool -> {
    Word.sum(
      Nat.add(p, m),
      word.Word.join(p, m, at, b),
      word.Word.join(p, m, ct, d),
      k
    )
    == word.Word.join(
      p,
      m,
      Word.sum(p, at, ct, k),
      Word.sum(m, b, d, Word.carry(p, at, ct, k))
    )
    : Word(Nat.add(p, m))
  }
) -> {
  Word.adc.con(
    Nat.add(p, m),
    word.Word.join(p, m, at, b),
    word.Word.join(p, m, ct, d),
    False{},
    sk
  )
  == word.Word.join(
    1n+p,
    m,
    Word.adc.con(p, at, ct, False{}, sk),
    Word.sum(m, b, d, Word.carry(p, at, ct, Pair.snd(Bool, Bool, sk)))
  )
  : Word(1n+Nat.add(p, m))
}:
  (s, k) = sk
  -n = Nat.add(p, m)
  -x = Word.sum(
    n, word.Word.join(p, m, at, b), word.Word.join(p, m, ct, d), k
  )
  -y = word.Word.join(
    p, m, Word.sum(p, at, ct, k), Word.sum(m, b, d, Word.carry(p, at, ct, k))
  )
  Word.con_same(n, s, x, y, ih(k))

def Word.sum_join(
  n: Nat,
  -m: Nat,
  a: Word(n),
  -b: Word(m),
  c: Word(n),
  -d: Word(m),
  k: Bool
) -> {
  Word.sum(
    Nat.add(n, m),
    word.Word.join(n, m, a, b),
    word.Word.join(n, m, c, d),
    k
  )
  == word.Word.join(
    n,
    m,
    Word.sum(n, a, c, k),
    Word.sum(m, b, d, Word.carry(n, a, c, k))
  )
  : Word(Nat.add(n, m))
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a c:
        case WCon{ab, at} WCon{cb, ct}:
          Word.sum_join.con(
            p,
            m,
            at,
            b,
            ct,
            d,
            Bool.full_add(ab, cb, k),
            x => Word.sum_join(p, m, at, b, ct, d, x)
          )

# The bits of two words joined, turned, are the bits of each turned.
def Word.not_join(n: Nat, -m: Nat, c: Word(n), -d: Word(m)) -> {
  word.Word.join(n, m, Word.not(n, c), Word.not(m, d))
  == Word.not(Nat.add(n, m), word.Word.join(n, m, c, d))
  : Word(Nat.add(n, m))
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match c:
        case WCon{h, t}:
          -x = Word.not(Nat.add(p, m), word.Word.join(p, m, t, d))
          -y = word.Word.join(p, m, Word.not(p, t), Word.not(m, d))
          -k = Nat.add(p, m)
          Word.con_same(k, Bool.not(h), y, x, Word.not_join(p, m, t, d))

# A word and no bits, with no carry, sum to the word.
def Word.sum_zero(n: Nat, x: Word(n)) -> {
  Word.sum(n, x, Word.zero(n), False{}) == x : Word(n)
}:
  match n:
    case 0n:
      match x:
        case WNil{}:
          {==}
    case 1n+p:
      match x:
        case WCon{False{}, t}:
          -y = Word.sum(p, t, Word.zero(p), False{})
          Word.con_same(p, False{}, y, t, Word.sum_zero(p, t))
        case WCon{True{}, t}:
          -y = Word.sum(p, t, Word.zero(p), False{})
          Word.con_same(p, True{}, y, t, Word.sum_zero(p, t))

# A word and all bits, with a carry, sum to the word.
def Word.sum_ones(n: Nat, x: Word(n)) -> {
  Word.sum(n, x, Word.not(n, Word.zero(n)), True{}) == x : Word(n)
}:
  match n:
    case 0n:
      match x:
        case WNil{}:
          {==}
    case 1n+p:
      match x:
        case WCon{False{}, t}:
          -y = Word.sum(p, t, Word.not(p, Word.zero(p)), True{})
          Word.con_same(p, False{}, y, t, Word.sum_ones(p, t))
        case WCon{True{}, t}:
          -y = Word.sum(p, t, Word.not(p, Word.zero(p)), True{})
          Word.con_same(p, True{}, y, t, Word.sum_ones(p, t))

# A word's bits turned and the word, with a carry, sum to no bits.
def Word.sum_not(n: Nat, c: Word(n)) -> {
  Word.sum(n, Word.not(n, c), c, True{}) == Word.zero(n) : Word(n)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match c:
        case WCon{False{}, t}:
          -y = Word.sum(p, Word.not(p, t), t, True{})
          Word.con_same(p, False{}, y, Word.zero(p), Word.sum_not(p, t))
        case WCon{True{}, t}:
          -y = Word.sum(p, Word.not(p, t), t, True{})
          Word.con_same(p, False{}, y, Word.zero(p), Word.sum_not(p, t))

# One of two carries, of which the other is Bool.mix(y, x, z): the two are
# x and y, in the order that z says when they differ.
def Bool.mix(x: Bool, y: Bool, z: Bool) -> Bool:
  match x y:
    case False{} False{}:
      False{}
    case False{} True{}:
      z
    case True{} False{}:
      Bool.not(z)
    case True{} True{}:
      True{}

# Three words summed, the first two first, or the last two first: one
# word, when the two carries are as many on each side.
def Word.sum3.says(
  p: Nat, at: Word(p), bt: Word(p), ct: Word(p), x: Bool, y: Bool, z: Bool
) -> Type:
  -u = Bool.mix(x, y, z)
  -v = Bool.mix(y, x, z)
  {
    Word.sum(p, Word.sum(p, at, bt, x), ct, y)
    == Word.sum(p, at, Word.sum(p, bt, ct, u), v)
    : Word(p)
  }

def Word.sum3.bit(
  -p: Nat,
  ab: Bool,
  bb: Bool,
  cb: Bool,
  -at: Word(p),
  -bt: Word(p),
  -ct: Word(p),
  k1: Bool,
  k2: Bool,
  sw: Bool,
  ih: @h: Bool -> @x: Bool -> @y: Bool -> @z: Bool -> {
    WCon{h, Word.sum(p, Word.sum(p, at, bt, x), ct, y)}
    == WCon{
      h,
      Word.sum(
        p, at, Word.sum(p, bt, ct, Bool.mix(x, y, z)), Bool.mix(y, x, z)
      )
    }
    : Word(1n+p)
  }
) -> Word.sum3.says(
  1n+p, WCon{ab, at}, WCon{bb, bt}, WCon{cb, ct}, k1, k2, sw
):
  match ab bb cb k1 k2 sw:
    case False{} False{} False{} False{} False{} sw:
      ih(False{})(False{})(False{})(False{})
    case False{} False{} False{} False{} True{} False{}:
      ih(True{})(False{})(False{})(False{})
    case False{} False{} False{} False{} True{} True{}:
      ih(True{})(False{})(False{})(False{})
    case False{} False{} False{} True{} False{} False{}:
      ih(True{})(False{})(False{})(False{})
    case False{} False{} False{} True{} False{} True{}:
      ih(True{})(False{})(False{})(False{})
    case False{} False{} False{} True{} True{} sw:
      ih(False{})(False{})(True{})(False{})
    case False{} False{} True{} False{} False{} sw:
      ih(True{})(False{})(False{})(False{})
    case False{} False{} True{} False{} True{} False{}:
      ih(False{})(False{})(True{})(False{})
    case False{} False{} True{} False{} True{} True{}:
      ih(False{})(False{})(True{})(True{})
    case False{} False{} True{} True{} False{} False{}:
      ih(False{})(False{})(True{})(True{})
    case False{} False{} True{} True{} False{} True{}:
      ih(False{})(False{})(True{})(False{})
    case False{} False{} True{} True{} True{} sw:
      ih(True{})(False{})(True{})(True{})
    case False{} True{} False{} False{} False{} sw:
      ih(True{})(False{})(False{})(False{})
    case False{} True{} False{} False{} True{} False{}:
      ih(False{})(False{})(True{})(False{})
    case False{} True{} False{} False{} True{} True{}:
      ih(False{})(False{})(True{})(True{})
    case False{} True{} False{} True{} False{} False{}:
      ih(False{})(True{})(False{})(False{})
    case False{} True{} False{} True{} False{} True{}:
      ih(False{})(True{})(False{})(True{})
    case False{} True{} False{} True{} True{} sw:
      ih(True{})(True{})(False{})(False{})
    case False{} True{} True{} False{} False{} sw:
      ih(False{})(False{})(True{})(True{})
    case False{} True{} True{} False{} True{} False{}:
      ih(True{})(False{})(True{})(True{})
    case False{} True{} True{} False{} True{} True{}:
      ih(True{})(False{})(True{})(True{})
    case False{} True{} True{} True{} False{} False{}:
      ih(True{})(True{})(False{})(False{})
    case False{} True{} True{} True{} False{} True{}:
      ih(True{})(True{})(False{})(False{})
    case False{} True{} True{} True{} True{} sw:
      ih(False{})(True{})(True{})(False{})
    case True{} False{} False{} False{} False{} sw:
      ih(True{})(False{})(False{})(False{})
    case True{} False{} False{} False{} True{} False{}:
      ih(False{})(False{})(True{})(False{})
    case True{} False{} False{} False{} True{} True{}:
      ih(False{})(False{})(True{})(False{})
    case True{} False{} False{} True{} False{} False{}:
      ih(False{})(True{})(False{})(True{})
    case True{} False{} False{} True{} False{} True{}:
      ih(False{})(True{})(False{})(True{})
    case True{} False{} False{} True{} True{} sw:
      ih(True{})(True{})(False{})(True{})
    case True{} False{} True{} False{} False{} sw:
      ih(False{})(False{})(True{})(False{})
    case True{} False{} True{} False{} True{} False{}:
      ih(True{})(False{})(True{})(False{})
    case True{} False{} True{} False{} True{} True{}:
      ih(True{})(False{})(True{})(True{})
    case True{} False{} True{} True{} False{} False{}:
      ih(True{})(True{})(False{})(False{})
    case True{} False{} True{} True{} False{} True{}:
      ih(True{})(True{})(False{})(True{})
    case True{} False{} True{} True{} True{} sw:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} False{} False{} False{} sw:
      ih(False{})(True{})(False{})(True{})
    case True{} True{} False{} False{} True{} False{}:
      ih(True{})(True{})(False{})(True{})
    case True{} True{} False{} False{} True{} True{}:
      ih(True{})(True{})(False{})(False{})
    case True{} True{} False{} True{} False{} False{}:
      ih(True{})(True{})(False{})(False{})
    case True{} True{} False{} True{} False{} True{}:
      ih(True{})(True{})(False{})(True{})
    case True{} True{} False{} True{} True{} sw:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} True{} False{} False{} sw:
      ih(True{})(True{})(False{})(False{})
    case True{} True{} True{} False{} True{} False{}:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} True{} False{} True{} True{}:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} True{} True{} False{} False{}:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} True{} True{} False{} True{}:
      ih(False{})(True{})(True{})(False{})
    case True{} True{} True{} True{} True{} sw:
      ih(True{})(True{})(True{})(False{})

def Word.sum3(
  n: Nat, a: Word(n), b: Word(n), c: Word(n), k1: Bool, k2: Bool, sw: Bool
) -> Word.sum3.says(n, a, b, c, k1, k2, sw):
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a b c:
        case WCon{ab, at} WCon{bb, bt} WCon{cb, ct}:
          Word.sum3.bit(p, ab, bb, cb, at, bt, ct, k1, k2, sw, (
            h => x => y => z =>
              -l = Word.sum(p, Word.sum(p, at, bt, x), ct, y)
              -m = Word.sum(p, bt, ct, Bool.mix(x, y, z))
              -r = Word.sum(p, at, m, Bool.mix(y, x, z))
              Word.con_same(p, h, l, r, Word.sum3(p, at, bt, ct, x, y, z))
          ))

# A sum, then no bits and a carry, is the sum after that carry.
def Word.sum_carry(+n: Nat, +b: Word(n), +d: Word(n), k: Bool) -> {
  Word.sum(n, b, d, k)
  == Word.sum(n, Word.sum(n, b, d, False{}), Word.zero(n), k)
  : Word(n)
}:
  match k:
    case False{}:
      -W = Word(n)
      -l = Word.sum(n, Word.sum(n, b, d, False{}), Word.zero(n), False{})
      Equal.sym(W, l, Word.sum(n, b, d, False{}), (
        %Word.sum_zero(n, d) : {l == Word.sum(n, b, _, False{}) : W}
        Word.sum3(n, b, d, Word.zero(n), False{}, False{}, False{})
      ))
    case True{}:
      -W = Word(n)
      -l = Word.sum(n, Word.sum(n, b, d, False{}), Word.zero(n), True{})
      Equal.sym(W, l, Word.sum(n, b, d, True{}), (
        %Word.sum_zero(n, d) : {l == Word.sum(n, b, _, True{}) : W}
        Word.sum3(n, b, d, Word.zero(n), False{}, True{}, False{})
      ))

# A sum with a carry, then all bits and a carry, is the sum after that
# carry.
def Word.sum_borrow(+n: Nat, +b: Word(n), +d: Word(n), k: Bool) -> {
  Word.sum(n, b, d, k)
  == Word.sum(n, Word.sum(n, b, d, True{}), Word.not(n, Word.zero(n)), k)
  : Word(n)
}:
  match k:
    case False{}:
      -W = Word(n)
      -o = Word.not(n, Word.zero(n))
      -l = Word.sum(n, Word.sum(n, b, d, True{}), o, False{})
      Equal.sym(W, l, Word.sum(n, b, d, False{}), (
        %Word.sum_ones(n, d) : {l == Word.sum(n, b, _, False{}) : W}
        Word.sum3(
          n, b, d, Word.not(n, Word.zero(n)), True{}, False{}, False{}
        )
      ))
    case True{}:
      -W = Word(n)
      -o = Word.not(n, Word.zero(n))
      -l = Word.sum(n, Word.sum(n, b, d, True{}), o, True{})
      Equal.sym(W, l, Word.sum(n, b, d, True{}), (
        %Word.sum_ones(n, d) : {l == Word.sum(n, b, _, True{}) : W}
        Word.sum3(
          n, b, d, Word.not(n, Word.zero(n)), True{}, True{}, False{}
        )
      ))

# Word: carries
# -------------

# Whether t says less, or equal when k.
def Cmp.under(k: Bool, t: Cmp) -> Bool:
  match t:
    case LT{}:
      True{}
    case EQ{}:
      k
    case GT{}:
      False{}

# Less is under, when equal is not.
def Cmp.lt_under(t: Cmp) -> {Cmp.under(False{}, t) == Cmp.is_lt(t) : Bool}:
  match t:
    case LT{}:
      {==}
    case EQ{}:
      {==}
    case GT{}:
      {==}

# Two words compare under k as their bits after the first do, under what
# the first bits say.
def Cmp.under_fin(-s: Bool, -a: Bool, -k: Bool, t: Cmp) -> {
  Cmp.under(Cmp.under(k, Bool.cmp(s, a)), t)
  == Cmp.under(k, Word.cmp.fin(s, a, t))
  : Bool
}:
  match t:
    case LT{}:
      {==}
    case EQ{}:
      {==}
    case GT{}:
      {==}

# The carry out of a bit's sum is whether the sum's bit is under the
# first bit.
def Bool.carry_cmp(a: Bool, c: Bool, k: Bool) -> {
  Pair.snd(Bool, Bool, Bool.full_add(a, c, k))
  == Cmp.under(k, Bool.cmp(Pair.fst(Bool, Bool, Bool.full_add(a, c, k)), a))
  : Bool
}:
  match a c k:
    case False{} False{} False{}:
      {==}
    case False{} False{} True{}:
      {==}
    case False{} True{} False{}:
      {==}
    case False{} True{} True{}:
      {==}
    case True{} False{} False{}:
      {==}
    case True{} False{} True{}:
      {==}
    case True{} True{} False{}:
      {==}
    case True{} True{} True{}:
      {==}

# The carry out of a sum is whether the sum is under its first word:
# under or equal, after a carry.
def Word.carry_cmp.con(
  +p: Nat,
  -ab: Bool,
  +at: Word(p),
  +ct: Word(p),
  -k: Bool,
  sk: Bool & Bool,
  ih: @x: Bool -> {
    Word.carry(p, at, ct, x)
    == Cmp.under(x, Word.cmp(p, Word.sum(p, at, ct, x), at))
    : Bool
  }
) -> (
  {
    Pair.snd(Bool, Bool, sk)
    == Cmp.under(k, Bool.cmp(Pair.fst(Bool, Bool, sk), ab))
    : Bool
  } ->
  {
    Word.carry(p, at, ct, Pair.snd(Bool, Bool, sk))
    == Cmp.under(
      k,
      Word.cmp(1n+p, Word.adc.con(p, at, ct, False{}, sk), WCon{ab, at})
    )
    : Bool
  }
):
  (s, +j) = sk
  +t = Word.cmp(p, Word.sum(p, at, ct, j), at)
  -c = Word.carry(p, at, ct, j)
  e =>
    %Cmp.under_fin(s, ab, k, t) : {c == _ : Bool}
    %e : {c == Cmp.under(_, t) : Bool}
    ih(j)

def Word.carry_cmp(+n: Nat, a: Word(n), c: Word(n), +k: Bool) -> {
  Word.carry(n, a, c, k)
  == Cmp.under(k, Word.cmp(n, Word.sum(n, a, c, k), a))
  : Bool
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a c:
        case WCon{+ab, +at} WCon{+cb, +ct}:
          Word.carry_cmp.con(
            p,
            ab,
            at,
            ct,
            k,
            Bool.full_add(ab, cb, k),
            x => Word.carry_cmp(p, at, ct, x)
          )(Bool.carry_cmp(ab, cb, k))

# The carry out of a sum with no carry is whether the sum is less than
# its first word.
def Word.carry_lt(+n: Nat, +a: Word(n), +c: Word(n)) -> {
  Word.carry(n, a, c, False{})
  == Cmp.is_lt(Word.cmp(n, Word.sum(n, a, c, False{}), a))
  : Bool
}:
  +t = Word.cmp(n, Word.sum(n, a, c, False{}), a)
  %Cmp.lt_under(t) : {Word.carry(n, a, c, False{}) == _ : Bool}
  Word.carry_cmp(n, a, c, False{})

# The carry out of a bit less a bit is whether the first is not under the
# second.
def Bool.borrow_cmp(a: Bool, c: Bool, k: Bool) -> {
  Bool.not(Pair.snd(Bool, Bool, Bool.full_add(a, Bool.not(c), k)))
  == Cmp.under(Bool.not(k), Bool.cmp(a, c))
  : Bool
}:
  match a c k:
    case False{} False{} False{}:
      {==}
    case False{} False{} True{}:
      {==}
    case False{} True{} False{}:
      {==}
    case False{} True{} True{}:
      {==}
    case True{} False{} False{}:
      {==}
    case True{} False{} True{}:
      {==}
    case True{} True{} False{}:
      {==}
    case True{} True{} True{}:
      {==}

# The carry out of a word and another's bits turned is whether the first
# is not under the second: under or equal, with no carry.
def Word.borrow_cmp(+n: Nat, a: Word(n), c: Word(n), +k: Bool) -> {
  Word.carry(n, a, Word.not(n, c), k)
  == Bool.not(Cmp.under(Bool.not(k), Word.cmp(n, a, c)))
  : Bool
}:
  match n:
    case 0n:
      match k:
        case False{}:
          {==}
        case True{}:
          {==}
    case 1n+p:
      match a c:
        case WCon{+ab, +at} WCon{+cb, +ct}:
          +t = Word.cmp(p, at, ct)
          +j = Pair.snd(Bool, Bool, Bool.full_add(ab, Bool.not(cb), k))
          -l = Word.carry(p, at, Word.not(p, ct), j)
          %Cmp.under_fin(ab, cb, Bool.not(k), t) : {l == Bool.not(_) : Bool}
          %Bool.borrow_cmp(ab, cb, k) : {
            l == Bool.not(Cmp.under(_, t)) : Bool
          }
          Word.borrow_cmp(p, at, ct, j)

# The carry out of a word less another is whether it is not less.
def Word.borrow_lt(+n: Nat, +a: Word(n), +c: Word(n)) -> {
  Word.carry(n, a, Word.not(n, c), True{})
  == Bool.not(Cmp.is_lt(Word.cmp(n, a, c)))
  : Bool
}:
  -l = Word.carry(n, a, Word.not(n, c), True{})
  %Cmp.lt_under(Word.cmp(n, a, c)) : {l == Bool.not(_) : Bool}
  Word.borrow_cmp(n, a, c, True{})

# U64: sums
# ---------

# A number and a carry sum as the words do.
def U32.add_carry(k: Bool, v: Word(32n)) -> {
  U32{Word.sum(32n, v, Word.zero(32n), k)}
  == U32.add(U32{v}, Bool.to_u32(k))
  : U32
}:
  match k:
    case False{}:
      {==}
    case True{}:
      match v:
        case WCon{False{}, t}:
          {==}
        case WCon{True{}, t}:
          {==}

# A number less a carry is the word, all bits, and the carry turned.
def U32.sub_carry(k: Bool, v: Word(32n)) -> {
  U32{Word.sum(32n, v, Word.not(32n, Word.zero(32n)), Bool.not(k))}
  == U32.sub(U32{v}, Bool.to_u32(k))
  : U32
}:
  match k:
    case False{}:
      -x = Word.sum(32n, v, Word.not(32n, Word.zero(32n)), True{})
      -y = Word.adc(32n, v, Word.zero(32n), True{}, True{})
      Equal.cong(Word(32n), U32, w => U32{w}, x, y, (
        Word.sub_not(32n, v, Word.zero(32n), True{})
      ))
    case True{}:
      match v:
        case WCon{False{}, t}:
          -x = Word.sum(31n, t, Word.not(31n, Word.zero(31n)), False{})
          -y = Word.adc(31n, t, Word.zero(31n), True{}, False{})
          Equal.cong(Word(31n), U32, w => U32{WCon{True{}, w}}, x, y, (
            Word.sub_not(31n, t, Word.zero(31n), False{})
          ))
        case WCon{True{}, t}:
          -x = Word.sum(31n, t, Word.not(31n, Word.zero(31n)), True{})
          -y = Word.adc(31n, t, Word.zero(31n), True{}, True{})
          Equal.cong(Word(31n), U32, w => U32{WCon{False{}, w}}, x, y, (
            Word.sub_not(31n, t, Word.zero(31n), True{})
          ))

# Two words of 32 bits as one of 64.
def U64.join(a: Word(32n), b: Word(32n)) -> Word(64n):
  word.Word.join(32n, 32n, a, b)

# The number of 64 bits.
def U64.of_word(+w: Word(64n)) -> word.U64:
  a = word.Word.head(32n, 32n, w)
  b = word.Word.tail(32n, 32n, w)
  word.U64{U32{a}, U32{b}}

# A number is the number of its 64 bits.
def U64.of_word_back(x: word.U64) -> {
  U64.of_word(word.U64.word(x)) == x : word.U64
}:
  match x:
    case word.U64{U32{+a}, U32{b}}:
      -N = word.U64
      -h = word.Word.head(32n, 32n, U64.join(a, b))
      -t = word.Word.tail(32n, 32n, U64.join(a, b))
      -l = {word.U64{U32{h}, U32{t}} : N}
      %Word.head_join(32n, 32n, a, b) : {l == word.U64{U32{_}, U32{b}} : N}
      %Word.tail_join(32n, 32n, a, b) : {l == word.U64{U32{h}, U32{_}} : N}
      {==}

# Two numbers of the same 64 bits are one.
def U64.word_same(+x: word.U64, +y: word.U64) -> (
  {word.U64.word(x) == word.U64.word(y) : Word(64n)} ->
  {x == y : word.U64}
):
  -N = word.U64
  -l = U64.of_word(word.U64.word(x))
  e =>
    %U64.of_word_back(y) : {x == _ : N}
    %e : {x == U64.of_word(_) : N}
    Equal.sym(N, l, x, U64.of_word_back(x))

# The 64 bits of a sum are the sum of the 64 bits.
def U64.add_word(x: word.U64, y: word.U64) -> {
  Word.sum(64n, word.U64.word(x), word.U64.word(y), False{})
  == word.U64.word(word.U64.add(x, y))
  : Word(64n)
}:
  match x y:
    case word.U64{U32{+a}, U32{+b}} word.U64{U32{+c}, U32{+d}}:
      -W = Word(64n)
      -s = Word.sum(32n, a, c, False{})
      +t = Word.sum(32n, b, d, False{})
      +k = Cmp.is_lt(Word.cmp(32n, Word.sum(32n, a, c, False{}), a))
      -r = Word.sum(64n, U64.join(a, b), U64.join(c, d), False{})
      %U32.add_carry(k, t) : {r == word.U64.word(word.U64{U32{s}, _}) : W}
      %Word.sum_carry(32n, b, d, k) : {r == U64.join(s, _) : W}
      %Word.carry_lt(32n, a, c) : {
        r == U64.join(s, Word.sum(32n, b, d, _)) : W
      }
      Word.sum_join(32n, 32n, a, b, c, d, False{})

# The 64 bits of a number less another are the sum of the first's and
# the second's turned, with a carry.
def U64.sub_word(x: word.U64, y: word.U64) -> {
  Word.sum(64n, word.U64.word(x), Word.not(64n, word.U64.word(y)), True{})
  == word.U64.word(word.U64.sub(x, y))
  : Word(64n)
}:
  match x y:
    case word.U64{U32{+a}, U32{+b}} word.U64{U32{+c}, U32{+d}}:
      -W = Word(64n)
      -o = Word.not(32n, Word.zero(32n))
      -u = Word.adc(32n, a, c, True{}, True{})
      +v = Word.adc(32n, b, d, True{}, True{})
      +q = Cmp.is_lt(Word.cmp(32n, a, c))
      +nc = Word.not(32n, c)
      +nd = Word.not(32n, d)
      +j = Word.carry(32n, a, nc, True{})
      -sa = Word.sum(32n, a, nc, True{})
      -sb = Word.sum(32n, b, nd, True{})
      -ab = U64.join(a, b)
      -r = Word.sum(64n, ab, Word.not(64n, U64.join(c, d)), True{})
      -e = U64.join(sa, Word.sum(32n, b, nd, j))
      %U32.sub_carry(q, v) : {r == word.U64.word(word.U64{U32{u}, _}) : W}
      %Word.sub_not(32n, a, c, True{}) : {
        r == U64.join(_, Word.sum(32n, v, o, Bool.not(q))) : W
      }
      %Word.sub_not(32n, b, d, True{}) : {
        r == U64.join(sa, Word.sum(32n, _, o, Bool.not(q))) : W
      }
      %Word.borrow_lt(32n, a, c) : {
        r == U64.join(sa, Word.sum(32n, sb, o, _)) : W
      }
      %Word.sum_borrow(32n, b, nd, j) : {r == U64.join(sa, _) : W}
      %Word.not_join(32n, 32n, c, d) : {
        Word.sum(64n, ab, _, True{}) == e : W
      }
      Word.sum_join(32n, 32n, a, b, nc, nd, True{})

# Addition is of a group, and U64.sub takes away what U64.add added.
def U64.add_comm(+x: word.U64, +y: word.U64) -> {
  word.U64.add(x, y) == word.U64.add(y, x) : word.U64
}:
  -W = Word(64n)
  +a = word.U64.word(x)
  +b = word.U64.word(y)
  U64.word_same(word.U64.add(x, y), word.U64.add(y, x))((
    %U64.add_word(y, x) : {word.U64.word(word.U64.add(x, y)) == _ : W}
    %U64.add_word(x, y) : {_ == Word.sum(64n, b, a, False{}) : W}
    Word.add_comm.go(64n, a, b, False{})
  ))

def U64.add_assoc(+x: word.U64, +y: word.U64, +z: word.U64) -> {
  word.U64.add(word.U64.add(x, y), z)
  == word.U64.add(x, word.U64.add(y, z))
  : word.U64
}:
  -W = Word(64n)
  +a = word.U64.word(x)
  +b = word.U64.word(y)
  +c = word.U64.word(z)
  +xy = word.U64.add(x, y)
  +yz = word.U64.add(y, z)
  -l = word.U64.word(word.U64.add(xy, z))
  -r = Word.sum(64n, a, Word.sum(64n, b, c, False{}), False{})
  U64.word_same(word.U64.add(xy, z), word.U64.add(x, yz))((
    %U64.add_word(x, yz) : {l == _ : W}
    %U64.add_word(y, z) : {l == Word.sum(64n, a, _, False{}) : W}
    %U64.add_word(xy, z) : {_ == r : W}
    %U64.add_word(x, y) : {Word.sum(64n, _, c, False{}) == r : W}
    Word.sum3(64n, a, b, c, False{}, False{}, False{})
  ))

def U64.add_zero(+x: word.U64) -> {
  word.U64.add(x, word.U64.zero()) == x : word.U64
}:
  -W = Word(64n)
  +a = word.U64.word(x)
  U64.word_same(word.U64.add(x, word.U64.zero()), x)((
    %U64.add_word(x, word.U64.zero()) : {_ == a : W}
    Word.sum_zero(64n, a)
  ))

def U64.sub_add(+x: word.U64, +c: word.U64) -> {
  word.U64.add(word.U64.sub(x, c), c) == x : word.U64
}:
  -W = Word(64n)
  +a = word.U64.word(x)
  +b = word.U64.word(c)
  +s = word.U64.sub(x, c)
  -l = Word.sum(64n, Word.sum(64n, a, Word.not(64n, b), True{}), b, False{})
  U64.word_same(word.U64.add(s, c), x)((
    %U64.add_word(s, c) : {_ == a : W}
    %U64.sub_word(x, c) : {Word.sum(64n, _, b, False{}) == a : W}
    %Word.sum_zero(64n, a) : {l == _ : W}
    %Word.sum_not(64n, b) : {l == Word.sum(64n, a, _, False{}) : W}
    Word.sum3(64n, a, Word.not(64n, b), b, True{}, False{}, False{})
  ))

def U64.add_sub(+x: word.U64, +c: word.U64) -> {
  word.U64.sub(word.U64.add(x, c), c) == x : word.U64
}:
  -W = Word(64n)
  +a = word.U64.word(x)
  +b = word.U64.word(c)
  +s = word.U64.add(x, c)
  +n = Word.not(64n, word.U64.word(c))
  -l = Word.sum(64n, Word.sum(64n, a, b, False{}), n, True{})
  U64.word_same(word.U64.sub(s, c), x)((
    %U64.sub_word(s, c) : {_ == a : W}
    %U64.add_word(x, c) : {Word.sum(64n, _, n, True{}) == a : W}
    %Word.sum_zero(64n, a) : {l == _ : W}
    %Word.sum_not(64n, b) : {l == Word.sum(64n, a, _, False{}) : W}
    %Word.add_comm.go(64n, b, n, True{}) : {
      l == Word.sum(64n, a, _, False{}) : W
    }
    Word.sum3(64n, a, b, n, False{}, True{}, True{})
  ))

# Bytes
# -----

# The bytes of n things are n.
def Bytes.size_vec(n: Nat, v: word.Vec(word.Byte, n)) -> {
  bytes.Bytes.size(bytes.Bytes.from_vec(n, v)) == n : Nat
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      (h, t) = v
      -m = bytes.Bytes.size(bytes.Bytes.from_vec(p, t))
      %Bytes.size_vec(p, t) : {1n+m == 1n+_ : Nat}
      {==}

def Bytes.vec_back(n: Nat, v: word.Vec(word.Byte, n)) -> {
  bytes.Bytes.vec(n, bytes.Bytes.from_vec(n, v)) == v : word.Vec(word.Byte, n)
}:
  match n:
    case 0n:
      match v:
        case Unit{}:
          {==}
    case 1n+p:
      (h, t) = v
      -V = word.Vec(word.Byte, p)
      -x = bytes.Bytes.vec(p, bytes.Bytes.from_vec(p, t))
      Equal.cong(
        V,
        word.Vec(word.Byte, 1n+p),
        y => (h, y),
        x,
        t,
        Bytes.vec_back(p, t)
      )

# Bytes with no more after them are those bytes.
def Bytes.push_nil(b: bytes.Bytes) -> {
  bytes.Bytes.push(b, bytes.BNil{}) == b : bytes.Bytes
}:
  match b:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      -B = bytes.Bytes
      -x = bytes.Bytes.push(t, bytes.BNil{})
      Equal.cong(B, B, z => bytes.BCon{h, z}, x, t, Bytes.push_nil(t))

# a, then b and c, are a and b, then c.
def Bytes.push_assoc(a: bytes.Bytes, -b: bytes.Bytes, -c: bytes.Bytes) -> {
  bytes.Bytes.push(a, bytes.Bytes.push(b, c))
  == bytes.Bytes.push(bytes.Bytes.push(a, b), c)
  : bytes.Bytes
}:
  match a:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      -B = bytes.Bytes
      -x = bytes.Bytes.push(t, bytes.Bytes.push(b, c))
      -y = bytes.Bytes.push(bytes.Bytes.push(t, b), c)
      Equal.cong(B, B, z => bytes.BCon{h, z}, x, y, Bytes.push_assoc(t, b, c))

# Bytes before others have as many bytes as they are.
def Bytes.has_size(b: bytes.Bytes, -rest: bytes.Bytes) -> {
  bytes.Bytes.has(bytes.Bytes.size(b), bytes.Bytes.push(b, rest))
  == True{}
  : Bool
}:
  match b:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      Bytes.has_size(t, rest)

# Bytes before others are the first bytes, as many as they are.
def Bytes.take_size(b: bytes.Bytes, -rest: bytes.Bytes) -> {
  bytes.Bytes.take(bytes.Bytes.size(b), bytes.Bytes.push(b, rest))
  == b
  : bytes.Bytes
}:
  match b:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      -B = bytes.Bytes
      -n = bytes.Bytes.size(t)
      -x = bytes.Bytes.take(n, bytes.Bytes.push(t, rest))
      Equal.cong(B, B, z => bytes.BCon{h, z}, x, t, Bytes.take_size(t, rest))

# After bytes before others, as many as they are, come the others.
def Bytes.drop_size(b: bytes.Bytes, -rest: bytes.Bytes) -> {
  bytes.Bytes.drop(bytes.Bytes.size(b), bytes.Bytes.push(b, rest))
  == rest
  : bytes.Bytes
}:
  match b:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      Bytes.drop_size(t, rest)

# Bytes that have n are their first n, then the others.
def Bytes.take_drop(n: Nat, d: bytes.Bytes) -> (
  {bytes.Bytes.has(n, d) == True{} : Bool} ->
  {
    d
    == bytes.Bytes.push(bytes.Bytes.take(n, d), bytes.Bytes.drop(n, d))
    : bytes.Bytes
  }
):
  match n d:
    case 0n d:
      e => {==}
    case 1n+p bytes.BNil{}:
      e => {==}
    case 1n+p bytes.BCon{h, t}:
      -B = bytes.Bytes
      -x = bytes.Bytes.push(bytes.Bytes.take(p, t), bytes.Bytes.drop(p, t))
      -f = {z => bytes.BCon{h, z} : B -> B}
      e => Equal.cong(B, B, f, t, x, Bytes.take_drop(p, t)(e))

# The first n of bytes that have n are n bytes.
def Bytes.take_has(n: Nat, d: bytes.Bytes) -> (
  {bytes.Bytes.has(n, d) == True{} : Bool} ->
  {bytes.Bytes.size(bytes.Bytes.take(n, d)) == n : Nat}
):
  match n d:
    case 0n d:
      e => {==}
    case 1n+p bytes.BNil{}:
      e => Empty.absurd({0n == 1n+p : Nat}, Bool.clash(e))
    case 1n+p bytes.BCon{h, t}:
      -x = bytes.Bytes.size(bytes.Bytes.take(p, t))
      e => Equal.cong(Nat, Nat, z => 1n+z, x, p, Bytes.take_has(p, t)(e))

# Bytes that have n are their first n as a Vec, then the others.
def Bytes.has_split(n: Nat, d: bytes.Bytes) -> (
  {bytes.Bytes.has(n, d) == True{} : Bool} ->
  {
    d
    == bytes.Bytes.push(
      bytes.Bytes.from_vec(n, bytes.Bytes.vec(n, bytes.Bytes.take(n, d))),
      bytes.Bytes.drop(n, d)
    )
    : bytes.Bytes
  }
):
  match n d:
    case 0n d:
      e => {==}
    case 1n+p bytes.BNil{}:
      -B = bytes.Bytes
      -v = bytes.Bytes.vec(1n+p, bytes.BNil{})
      -a = bytes.Bytes.from_vec(1n+p, v)
      -T = {bytes.BNil{} == bytes.Bytes.push(a, bytes.BNil{}) : B}
      e => Empty.absurd(T, Bool.clash(e))
    case 1n+p bytes.BCon{h, t}:
      -B = bytes.Bytes
      -v = bytes.Bytes.vec(p, bytes.Bytes.take(p, t))
      -a = bytes.Bytes.from_vec(p, v)
      -x = bytes.Bytes.push(a, bytes.Bytes.drop(p, t))
      -f = {z => bytes.BCon{h, z} : B -> B}
      e => Equal.cong(B, B, f, t, x, Bytes.has_split(p, t)(e))

# Reader
# ------

# Unit where r is Over, Empty where bytes are left.
def Reader.is_over(r: bytes.Reader) -> Type:
  match r:
    case bytes.Over{}:
      Unit
    case bytes.Left{d}:
      Empty

# What is left to read, and nothing when it is Over.
def Reader.data(r: bytes.Reader) -> bytes.Bytes:
  match r:
    case bytes.Over{}:
      bytes.BNil{}
    case bytes.Left{d}:
      d

# A reading that is Over has no bytes left.
def Reader.clash(
  -d: bytes.Bytes,
  e: {bytes.Over{} == bytes.Left{d} : bytes.Reader}
) -> Empty:
  %e : Reader.is_over(_)
  Unit{}

# Two readings that are one have the same bytes left.
def Reader.left_same(
  -a: bytes.Bytes,
  -b: bytes.Bytes,
  e: {bytes.Left{a} == bytes.Left{b} : bytes.Reader}
) -> {a == b : bytes.Bytes}:
  -R = bytes.Reader
  -x = {bytes.Left{a} : R}
  -y = {bytes.Left{b} : R}
  Equal.cong(R, bytes.Bytes, r => Reader.data(r), x, y, e)

# Bytes before others are taken whole, by their size, and the others left.
def Reader.take_size(+b: bytes.Bytes, -rest: bytes.Bytes) -> {
  bytes.Reader.take(bytes.Left{bytes.Bytes.push(b, rest)}, bytes.Bytes.size(b))
  == (b, bytes.Left{rest})
  : bytes.Bytes & bytes.Reader
}:
  -T = bytes.Bytes & bytes.Reader
  -n = bytes.Bytes.size(b)
  -d = bytes.Bytes.push(b, rest)
  -h = bytes.Bytes.has(n, d)
  -x = bytes.Bytes.take(n, d)
  -y = bytes.Bytes.drop(n, d)
  -s = {bytes.Left{rest} : bytes.Reader}
  e = Equal.sym(Bool, h, True{}, Bytes.has_size(b, rest))
  f = Equal.sym(bytes.Bytes, x, b, Bytes.take_size(b, rest))
  g = Equal.sym(bytes.Bytes, y, rest, Bytes.drop_size(b, rest))
  %e : {bytes.Reader.take.if(d, n, _) == (b, s) : T}
  %f : {(_, bytes.Left{y}) == (b, s) : T}
  %g : {(b, bytes.Left{_}) == (b, s) : T}
  {==}

# n bytes before others are taken whole, and the others left.
def Reader.take_push(
  +n: Nat,
  +v: word.Vec(word.Byte, n),
  -rest: bytes.Bytes
) -> {
  bytes.Reader.take(
    bytes.Left{bytes.Bytes.push(bytes.Bytes.from_vec(n, v), rest)},
    n
  )
  == (bytes.Bytes.from_vec(n, v), bytes.Left{rest})
  : bytes.Bytes & bytes.Reader
}:
  -T = bytes.Bytes & bytes.Reader
  +b = bytes.Bytes.from_vec(n, v)
  -r = {bytes.Left{bytes.Bytes.push(b, rest)} : bytes.Reader}
  -s = {bytes.Left{rest} : bytes.Reader}
  %Bytes.size_vec(n, v) : {bytes.Reader.take(r, _) == (b, s) : T}
  Reader.take_size(b, rest)

# If n bytes taken from d gave b and left `rest`, d is b, then `rest`, and
# b is n bytes; `h` is whether d has n bytes.
def Reader.take_if_one(
  h: Bool,
  +n: Nat,
  +d: bytes.Bytes,
  -b: bytes.Bytes,
  -rest: bytes.Bytes,
  -R: Type
) -> (
  {bytes.Bytes.has(n, d) == h : Bool} ->
  {
    bytes.Reader.take.if(d, n, h)
    == (b, bytes.Left{rest})
    : (bytes.Bytes & bytes.Reader)
  } ->
  (
    {d == bytes.Bytes.push(b, rest) : bytes.Bytes} ->
    {bytes.Bytes.size(b) == n : Nat} ->
    R
  ) ->
  R
):
  match h:
    case False{}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -x = {bytes.BNil{} : B}
      -o = {bytes.Over{} : Q}
      -l = {bytes.Left{rest} : Q}
      p => e => k => Pair.same(B, Q, x, o, b, l, R)(e)(
        i => j => Empty.absurd(R, Reader.clash(rest, j))
      )
    case True{}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -x = bytes.Bytes.take(n, d)
      -y = bytes.Bytes.drop(n, d)
      -o = {bytes.Left{y} : Q}
      -l = {bytes.Left{rest} : Q}
      -c = bytes.Bytes.push
      -has = bytes.Bytes.has(n, d)
      p => e => k => Pair.same(B, Q, x, o, b, l, R)(e)(
        i => j => Equal.twice(Bool, has, True{}, R, p)(
          p => q => Equal.twice(B, x, b, R, i)(
            i => f => k((
              %Reader.left_same(y, rest, j) : {d == c(b, _) : B}
              %i : {d == c(_, y) : B}
              Bytes.take_drop(n, d)(p)
            ))((
              %f : {bytes.Bytes.size(_) == n : Nat}
              Bytes.take_has(n, d)(q)
            ))
          )
        )
      )

# If n bytes taken from r gave b and left bytes `rest`, r had b, then
# `rest`, and b is n bytes.
def Reader.take_one(
  +n: Nat,
  r: bytes.Reader,
  -b: bytes.Bytes,
  -s: bytes.Reader,
  -rest: bytes.Bytes,
  -R: Type
) -> (
  {bytes.Reader.take(r, n) == (b, s) : (bytes.Bytes & bytes.Reader)} ->
  {s == bytes.Left{rest} : bytes.Reader} ->
  (
    {r == bytes.Left{bytes.Bytes.push(b, rest)} : bytes.Reader} ->
    {bytes.Bytes.size(b) == n : Nat} ->
    R
  ) ->
  R
):
  match r:
    case bytes.Over{}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -x = {bytes.BNil{} : B}
      -o = {bytes.Over{} : Q}
      -l = {bytes.Left{rest} : Q}
      e => f => k => Pair.same(B, Q, x, o, b, s, R)(e)(
        i => j =>
          Empty.absurd(R, Reader.clash(rest, Equal.trans(Q, o, s, l, j, f)))
      )
    case bytes.Left{+d}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -T = B & Q
      -i = {bytes.Left{d} : Q}
      -a = bytes.Bytes.push(b, rest)
      -o = {x => bytes.Left{x} : B -> Q}
      -has = bytes.Bytes.has(n, d)
      e => f => k =>
        g = Reader.take_if_one(bytes.Bytes.has(n, d), n, d, b, rest, R)({==})
        g((
          %f : {bytes.Reader.take(i, n) == (b, _) : T}
          e
        ))(x => k(Equal.cong(B, Q, o, d, a, x)))

# If bytes taken by a size that was read gave b and left bytes `rest`, the
# reader had b, then `rest`, and the size is b's, if b is under 2^32 bytes;
# `h` is whether the size's high half is 0.
def Reader.take_many_if_one(
  h: Bool,
  r: bytes.Reader,
  +lo: U32,
  +hi: U32,
  +b: bytes.Bytes,
  -s: bytes.Reader,
  -rest: bytes.Bytes,
  -R: Type
) -> (
  {U32.is_eq(hi, 0) == h : Bool} ->
  {
    bytes.Reader.take_many.if(r, U32.to_nat(lo), h)
    == (b, s)
    : (bytes.Bytes & bytes.Reader)
  } ->
  {s == bytes.Left{rest} : bytes.Reader} ->
  {
    U32.to_nat(U32.from_nat(bytes.Bytes.size(b))) == bytes.Bytes.size(b) : Nat
  } ->
  (
    {r == bytes.Left{bytes.Bytes.push(b, rest)} : bytes.Reader} ->
    {word.U64{lo, hi} == word.U64.from_nat(bytes.Bytes.size(b)) : word.U64} ->
    R
  ) ->
  R
):
  match h:
    case False{}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -x = {bytes.BNil{} : B}
      -o = {bytes.Over{} : Q}
      -l = {bytes.Left{rest} : Q}
      z => e => f => g => k => Pair.same(B, Q, x, o, b, s, R)(e)(
        i => j =>
          Empty.absurd(R, Reader.clash(rest, Equal.trans(Q, o, s, l, j, f)))
      )
    case True{}:
      -N = word.U64
      +n = bytes.Bytes.size(b)
      -m = U32.to_nat(U32.from_nat(n))
      -a = {word.U64{lo, hi} : N}
      z => e => f => g => k =>
        Reader.take_one(U32.to_nat(lo), r, b, s, rest, R)(e)(f)(
          x => y =>
            v = Equal.trans(Nat, m, n, U32.to_nat(lo), g, y)
            v = U32.to_nat_same(U32.from_nat(n), lo)(v)
            v = Equal.sym(U32, U32.from_nat(n), lo, v)
            k(x)((
              %U32.eq_same(hi, 0)(z) : {a == word.U64{U32.from_nat(n), _} : N}
              %v : {a == word.U64{_, hi} : N}
              {==}
            ))
        )

# Bytes before others are taken whole by their size as a number that was
# read, if that size is under 2^32.
def Reader.take_many_size(+b: bytes.Bytes, -rest: bytes.Bytes) -> (
  {
    U32.to_nat(U32.from_nat(bytes.Bytes.size(b))) == bytes.Bytes.size(b) : Nat
  } ->
  {
    bytes.Reader.take_many(
      bytes.Left{bytes.Bytes.push(b, rest)},
      word.U64.from_nat(bytes.Bytes.size(b))
    )
    == (b, bytes.Left{rest})
    : (bytes.Bytes & bytes.Reader)
  }
):
  -T = bytes.Bytes & bytes.Reader
  -n = bytes.Bytes.size(b)
  -m = U32.to_nat(U32.from_nat(n))
  -r = {bytes.Left{bytes.Bytes.push(b, rest)} : bytes.Reader}
  -s = {bytes.Left{rest} : bytes.Reader}
  e =>
    %Equal.sym(Nat, m, n, e) : {bytes.Reader.take(r, _) == (b, s) : T}
    Reader.take_size(b, rest)

# Read
# ----

# If a step of reading gives x and leaves s, what reads after it reads on
# from s with x.
def Read.bind_back(
  -A: Type,
  -B: Type,
  -m: bytes.Read(A),
  -f: A -> bytes.Read(B),
  -r: bytes.Reader,
  -x: A,
  -s: bytes.Reader,
  e: {m(r) == (x, s) : A & bytes.Reader}
) -> {f(x)(s) == bytes.Read.bind(A, B, m, f)(r) : B & bytes.Reader}:
  -T = B & bytes.Reader
  -P = A & bytes.Reader
  -y = f(x)(s)
  %Equal.sym(P, m(r), (x, s), e) : {y == bytes.Read.bind.go(A, B, f, _) : T}
  {==}

# What a step gave, and what read after it, when the two gave y: what
# follows from those follows.
def Read.bind_go_one(
  -A: Type,
  -B: Type,
  -f: A -> bytes.Read(B),
  p: A & bytes.Reader,
  -y: B & bytes.Reader,
  -R: Type
) -> (
  {bytes.Read.bind.go(A, B, f, p) == y : (B & bytes.Reader)} ->
  (
    @x: A ->
    @s: bytes.Reader ->
    (x => s => {p == (x, s) : (A & bytes.Reader)})(x, s) ->
    (x => s => {f(x)(s) == y : (B & bytes.Reader)})(x, s) ->
    R
  ) ->
  R
):
  (x, s) = p
  e => k => k(x)(s)({==})(e)

# If a step and what reads after it gave y, the step gave some x and left
# some s, and what reads after it gave y from them.
def Read.bind_one(
  -A: Type,
  -B: Type,
  m: bytes.Read(A),
  -f: A -> bytes.Read(B),
  r: bytes.Reader,
  -y: B & bytes.Reader,
  -R: Type
) -> (
  {bytes.Read.bind(A, B, m, f)(r) == y : (B & bytes.Reader)} ->
  (
    @x: A ->
    @s: bytes.Reader ->
    (x => s => {m(r) == (x, s) : (A & bytes.Reader)})(x, s) ->
    (x => s => {f(x)(s) == y : (B & bytes.Reader)})(x, s) ->
    R
  ) ->
  R
):
  Read.bind_go_one(A, B, f, m(r), y, R)

# The same of two steps and what reads after them.
def Read.bind_two(
  -A: Data,
  -B: Type,
  -C: Type,
  m: bytes.Read(A),
  n: A -> bytes.Read(B),
  -f: A -> B -> bytes.Read(C),
  r: bytes.Reader,
  -y: C & bytes.Reader,
  -R: Type
) -> (
  {
    bytes.Read.bind(A, C, m, a => bytes.Read.bind(B, C, n(a), f(a)))(r)
    == y
    : (C & bytes.Reader)
  } ->
  (
    @a: A ->
    @s: bytes.Reader ->
    {m(r) == (a, s) : A & bytes.Reader} ->
    @b: B ->
    @t: bytes.Reader ->
    {n(a)(s) == (b, t) : B & bytes.Reader} ->
    {f(a)(b)(t) == y : (C & bytes.Reader)} ->
    R
  ) ->
  R
):
  -g = {a => bytes.Read.bind(B, C, n(a), f(a)) : A -> bytes.Read(C)}
  e => k => Read.bind_one(A, C, m, g, r, y, R)(e)(
    +a => +s => i => j =>
      Read.bind_one(B, C, n(a), f(a), s, y, R)(j)(k(a)(s)(i))
  )

# The same of four steps and what reads after them.
def Read.bind_four(
  -A: Data,
  -B: Data,
  -C: Data,
  -D: Type,
  -E: Type,
  m: bytes.Read(A),
  n: A -> bytes.Read(B),
  o: A -> B -> bytes.Read(C),
  p: A -> B -> C -> bytes.Read(D),
  -f: A -> B -> C -> D -> bytes.Read(E),
  r: bytes.Reader,
  -y: E & bytes.Reader,
  -R: Type
) -> (
  {
    bytes.Read.bind(
      A,
      E,
      m,
      a => bytes.Read.bind(
        B,
        E,
        n(a),
        b => bytes.Read.bind(
          C,
          E,
          o(a)(b),
          c => bytes.Read.bind(D, E, p(a)(b)(c), f(a)(b)(c))
        )
      )
    )(r)
    == y
    : (E & bytes.Reader)
  } ->
  (
    @a: A ->
    @s: bytes.Reader ->
    {m(r) == (a, s) : A & bytes.Reader} ->
    @b: B ->
    @t: bytes.Reader ->
    {n(a)(s) == (b, t) : B & bytes.Reader} ->
    @c: C ->
    @u: bytes.Reader ->
    {o(a)(b)(t) == (c, u) : C & bytes.Reader} ->
    @d: D ->
    @v: bytes.Reader ->
    {p(a)(b)(c)(u) == (d, v) : D & bytes.Reader} ->
    {f(a)(b)(c)(d)(v) == y : (E & bytes.Reader)} ->
    R
  ) ->
  R
):
  -P = bytes.Read(E)
  -G = A -> B -> C -> P
  -h = {a => b => c => bytes.Read.bind(D, E, p(a)(b)(c), f(a)(b)(c)) : G}
  -g = {a => b => bytes.Read.bind(C, E, o(a)(b), h(a)(b)) : A -> B -> P}
  e => k => Read.bind_two(A, B, E, m, n, g, r, y, R)(e)(
    +a => s => i => +b => +t => j => l =>
      Read.bind_two(C, D, E, o(a)(b), p(a)(b), f(a)(b), t, y, R)(l)(
        k(a)(s)(i)(b)(t)(j)
      )
  )

# Four bytes' bits by one match (Bytes.word) are the number that
# Bytes.u32 joins bit by bit.
def Bytes.word_is(a: word.Byte, b: word.Byte, c: word.Byte, d: word.Byte) -> {
  bytes.Bytes.word(a, b, c, d) == bytes.Bytes.u32(a, b, c, d) : U32
}:
  match a b c d:
    case word.Byte{WCon{a0, WCon{a1, WCon{a2, WCon{a3, WCon{a4, WCon{a5,
    WCon{a6, WCon{a7, WNil{}}}}}}}}}} word.Byte{WCon{b0, WCon{b1, WCon{b2,
    WCon{b3, WCon{b4, WCon{b5, WCon{b6, WCon{b7, WNil{}}}}}}}}}}
    word.Byte{WCon{c0, WCon{c1, WCon{c2, WCon{c3, WCon{c4, WCon{c5, WCon{c6,
    WCon{c7, WNil{}}}}}}}}}} word.Byte{WCon{d0, WCon{d1, WCon{d2, WCon{d3,
    WCon{d4, WCon{d5, WCon{d6, WCon{d7, WNil{}}}}}}}}}}:
      {==}

# The reading of a number as it was first written: the next 8 bytes are
# taken, and the number is theirs, or of zeros where there are none.
def Reader.u64.go(p: bytes.Bytes & bytes.Reader) -> word.U64 & bytes.Reader:
  (b, r) = p
  (word.U64.from_bytes(bytes.Bytes.vec(8n, b)), r)

# A number is read as that reading reads it, also where 8 bytes are not
# left: by each count of bytes that a reader may have, up to 8.
def Reader.u64_same(r: bytes.Reader) -> {
  Reader.u64.go(bytes.Reader.take(r, 8n))
  == bytes.Reader.u64(r)
  : (word.U64 & bytes.Reader)
}:
  match r:
    case bytes.Over{}:
      {==}
    case bytes.Left{bytes.BNil{}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BNil{}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BNil{}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BNil{}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BCon{d,
      bytes.BNil{}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BCon{d,
      bytes.BCon{e, bytes.BNil{}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BCon{d,
      bytes.BCon{e, bytes.BCon{f, bytes.BNil{}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BCon{d,
      bytes.BCon{e, bytes.BCon{f, bytes.BCon{g, bytes.BNil{}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a, bytes.BCon{b, bytes.BCon{c, bytes.BCon{d,
      bytes.BCon{e, bytes.BCon{f, bytes.BCon{g, bytes.BCon{h, t}}}}}}}}}:
      -T = word.U64 & bytes.Reader
      -y1 = bytes.Bytes.u32(a, b, c, d)
      -y2 = bytes.Bytes.u32(e, f, g, h)
      -x1 = bytes.Bytes.word(a, b, c, d)
      -x2 = bytes.Bytes.word(e, f, g, h)
      -P1 = {
        z => {
          (word.U64{y1, y2}, bytes.Left{t})
          == (word.U64{z, y2}, bytes.Left{t}) : T
        } : U32 -> Type
      }
      -P2 = {
        z => {
          (word.U64{y1, y2}, bytes.Left{t})
          == (word.U64{x1, z}, bytes.Left{t}) : T
        } : U32 -> Type
      }
      q = Equal.move(
        U32, P1, y1, x1, Equal.sym(U32, x1, y1, Bytes.word_is(a, b, c, d)),
        {==}
      )
      Equal.move(
        U32, P2, y2, x2, Equal.sym(U32, x2, y2, Bytes.word_is(e, f, g, h)), q
      )

# The hash that the bytes left make of a state of 50 numbers, as SHA3-256
# soaks them, 136 bytes a block. Four bytes are one number, mixed into the
# slot i; when the block's 34th slot is mixed, the 24 rounds turn the state
# and the next block starts at slot 0 (`left`: the slots that the block
# still lacks, less one). Under four bytes left, each is mixed at its own
# place, then the pads: 0x06 after the last byte, 0x80 at the block's last;
# the state turned once more gives its first 32 bytes.
def Laws.soak.end(
  data: bytes.Bytes, +i: U32, a: Array<U32>
) -> hash.Hash:
  match data:
    case bytes.BNil{}:
      hash.Hash.out(hash.Keccak.byte(hash.Keccak.byte(a, i, 6), 135, 128))
    case bytes.BCon{h, t}:
      a = hash.Keccak.byte(a, i, word.Byte.to_u32(h))
      Laws.soak.end(t, (i + 1 : U32), a)

def Laws.soak(
  data: bytes.Bytes, +left: Nat, +i: U32, a: Array<U32>
) -> hash.Hash:
  match data left:
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 0n:
      a = hash.Keccak.mix(a[33], 33, bytes.Bytes.u32(b, c, d, e))
      Laws.soak(t, 33n, 0, hash.Keccak.keccak(a))
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 1n+p:
      a = hash.Keccak.mix(a[i], i, bytes.Bytes.u32(b, c, d, e))
      Laws.soak(t, p, (i + 1 : U32), a)
    case data left:
      Laws.soak.end(data, (4 * i : U32), a)

# Whether each byte of a is at most the byte of b at its place.
def Bytes.under(
  n: Nat, a: word.Vec(word.Byte, n), b: word.Vec(word.Byte, n)
) -> Bool:
  match n:
    case 0n:
      True{}
    case 1n+p:
      (x, a) = a
      (y, b) = b
      least = Nat.is_le(word.Byte.to_nat(x), word.Byte.to_nat(y))
      least && Bytes.under(p, a, b)

# A hash, hashed again k times.
def Laws.hashed(k: Nat, x: hash.Hash) -> hash.Hash:
  match k:
    case 0n:
      x
    case 1n+p:
      Laws.hashed(p, hash.Hash.again(x))

# A number pushed is the number read, and what came after it is left to
# read. Else a node would not read what another wrote.
# Hash
# ----
def u64_read(+n: word.U64, +rest: bytes.Bytes) -> (
  -pushed: bytes.Bytes = bytes.Bytes.push_u64(bytes.BNil{}, n)
  -reader: bytes.Reader = bytes.Left{bytes.Bytes.push(pushed, rest)}
  -result: word.U64 & bytes.Reader = (n, bytes.Left{rest})
  {bytes.Reader.u64(reader) == result : word.U64 & bytes.Reader}
):
  -T = word.U64 & bytes.Reader
  -V = word.Vec(word.Byte, 8n)
  +v = word.U64.bytes(n)
  -b = bytes.Bytes.from_vec(8n, v)
  -r = {bytes.Left{bytes.Bytes.push(b, rest)} : bytes.Reader}
  -s = {bytes.Left{rest} : bytes.Reader}
  -x = bytes.Reader.take(r, 8n)
  -y = bytes.Bytes.vec(8n, b)
  -z = word.U64.from_bytes(v)
  -P = bytes.Bytes & bytes.Reader
  e = Equal.sym(P, x, (b, s), Reader.take_push(8n, v, rest))
  f = Equal.sym(V, y, v, Bytes.vec_back(8n, v))
  g = Equal.sym(word.U64, z, n, U64.bytes_back(n))
  +i = bytes.Bytes.push(bytes.Bytes.from_vec(8n, v), rest)
  %Reader.u64_same(bytes.Left{i}) : {_ == (n, s) : T}
  %e : {Reader.u64.go(_) == (n, s) : T}
  %f : {(word.U64.from_bytes(_), s) == (n, s) : T}
  %g : {(_, s) == (n, s) : T}
  {==}

# If the reading of a number from bytes d gave n and left `rest`, d is n's
# bytes, then `rest`; `h` is whether d has 8 bytes.
def Reader.u64_if_one(
  h: Bool,
  +d: bytes.Bytes,
  -n: word.U64,
  -rest: bytes.Bytes
) -> (
  {bytes.Bytes.has(8n, d) == h : Bool} ->
  {
    Reader.u64.go(bytes.Reader.take.if(d, 8n, h))
    == (n, bytes.Left{rest})
    : (word.U64 & bytes.Reader)
  } ->
  {
    d
    == bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, n), rest)
    : bytes.Bytes
  }
):
  match h:
    case False{}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -u = bytes.Bytes.push_u64(bytes.BNil{}, n)
      -G = {d == bytes.Bytes.push(u, rest) : B}
      -x = word.U64.from_bytes(bytes.Bytes.vec(8n, bytes.BNil{}))
      -o = {bytes.Over{} : R}
      -l = {bytes.Left{rest} : R}
      p => e => Pair.same(word.U64, R, x, o, n, l, G)(e)(
        f => g => Empty.absurd(G, Reader.clash(rest, g))
      )
    case True{}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -u = bytes.Bytes.push_u64(bytes.BNil{}, n)
      -G = {d == bytes.Bytes.push(u, rest) : B}
      -k = bytes.Bytes.drop(8n, d)
      +v = bytes.Bytes.vec(8n, bytes.Bytes.take(8n, d))
      -x = word.U64.from_bytes(v)
      -i = {bytes.Left{k} : R}
      -l = {bytes.Left{rest} : R}
      -V = word.Vec(word.Byte, 8n)
      -q = {y => bytes.Bytes.from_vec(8n, y) : V -> B}
      -c = {y => z => bytes.Bytes.push(q(y), z) : V -> B -> B}
      b = Equal.sym(V, word.U64.bytes(x), v, U64.from_back(v))
      p => e => Pair.same(word.U64, R, x, i, n, l, G)(e)(
        f => g =>
          %Reader.left_same(k, rest, g) : {d == c(word.U64.bytes(n), _) : B}
          %f : {d == c(word.U64.bytes(_), k) : B}
          %b : {d == c(_, k) : B}
          Bytes.has_split(8n, d)(p)
      )

# If the reading of a number from r gave n and left bytes `rest`, r had
# n's bytes, then `rest`.
def Reader.u64_one(
  r: bytes.Reader,
  -n: word.U64,
  -s: bytes.Reader,
  -rest: bytes.Bytes
) -> (
  {bytes.Reader.u64(r) == (n, s) : (word.U64 & bytes.Reader)} ->
  {s == bytes.Left{rest} : bytes.Reader} ->
  {
    r
    == bytes.Left{bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, n), rest)}
    : bytes.Reader
  }
):
  match r:
    case bytes.Over{}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -u = bytes.Bytes.push_u64(bytes.BNil{}, n)
      -a = {bytes.Left{bytes.Bytes.push(u, rest)} : R}
      -G = {bytes.Over{} == a : R}
      -x = word.U64.from_bytes(bytes.Bytes.vec(8n, bytes.BNil{}))
      -o = {bytes.Over{} : R}
      -l = {bytes.Left{rest} : R}
      e => f => Pair.same(word.U64, R, x, o, n, s, G)(e)(
        g => h =>
          Empty.absurd(G, Reader.clash(rest, Equal.trans(R, o, s, l, h, f)))
      )
    case bytes.Left{+d}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -T = word.U64 & R
      -a = bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, n), rest)
      -i = {bytes.Left{d} : R}
      -o = {x => bytes.Left{x} : B -> R}
      e => f => Equal.cong(B, R, o, d, a, (
        g = Reader.u64_if_one(bytes.Bytes.has(8n, d), d, n, rest)({==})
        -x = Reader.u64.go(bytes.Reader.take(i, 8n))
        g((
          %f : {x == (n, _) : T}
          Equal.trans(
            T,
            x,
            bytes.Reader.u64(i),
            (n, s),
            Reader.u64_same(bytes.Left{d}),
            e
          )
        ))
      ))

# If a size read from r, and then as many bytes, gave b and left bytes
# `rest`, r had b's size, then b, then `rest`, if b is under 2^32 bytes.
def Reader.many_one(
  r: bytes.Reader,
  many: word.U64,
  +b: bytes.Bytes,
  +s: bytes.Reader,
  -q: bytes.Reader,
  -rest: bytes.Bytes
) -> (
  {bytes.Reader.u64(r) == (many, s) : (word.U64 & bytes.Reader)} ->
  {bytes.Reader.take_many(s, many) == (b, q) : (bytes.Bytes & bytes.Reader)} ->
  {q == bytes.Left{rest} : bytes.Reader} ->
  {
    U32.to_nat(U32.from_nat(bytes.Bytes.size(b))) == bytes.Bytes.size(b) : Nat
  } ->
  {
    r
    == bytes.Left{
      bytes.Bytes.push(
        bytes.Bytes.push_u64(
          bytes.BNil{},
          word.U64.from_nat(bytes.Bytes.size(b))
        ),
        bytes.Bytes.push(b, rest)
      )
    }
    : bytes.Reader
  }
):
  match many:
    case word.U64{+lo, +hi}:
      -B = bytes.Bytes
      -Q = bytes.Reader
      -c = bytes.Bytes.push
      -u = {x => bytes.Bytes.push_u64(bytes.BNil{}, x) : word.U64 -> B}
      -n = bytes.Bytes.size(b)
      -G = {r == bytes.Left{c(u(word.U64.from_nat(n)), c(b, rest))} : Q}
      -many = {word.U64{lo, hi} : word.U64}
      +zero = U32.is_eq(hi, 0)
      e => f => g => h =>
        Reader.take_many_if_one(zero, s, lo, hi, b, q, rest, G)({==})(f)(g)(h)(
          x => y =>
            %y : {r == bytes.Left{c(u(_), c(b, rest))} : Q}
            Reader.u64_one(r, many, s, c(b, rest))(e)(x)
        )

# A number pushed is read by the step that reads one, and what reads after
# it reads on with that number.
def Read.u64_bind(
  -B: Type,
  -f: word.U64 -> bytes.Read(B),
  +n: word.U64,
  +rest: bytes.Bytes
) -> {
  f(n)(bytes.Left{rest})
  == bytes.Read.bind(word.U64, B, bytes.Reader.u64, f)(
    bytes.Left{bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, n), rest)}
  )
  : B & bytes.Reader
}:
  -pushed = bytes.Bytes.push_u64(bytes.BNil{}, n)
  Read.bind_back(
    word.U64,
    B,
    bytes.Reader.u64,
    f,
    bytes.Left{bytes.Bytes.push(pushed, rest)},
    n,
    bytes.Left{rest},
    u64_read(n, rest)
  )

# Two numbers that Bytes.u32 makes of eight bytes are the two that
# Bytes.word makes of them.
def U64.words_is(
  a: word.Byte, b: word.Byte, c: word.Byte, d: word.Byte,
  e: word.Byte, f: word.Byte, g: word.Byte, h: word.Byte
) -> {
  word.U64{bytes.Bytes.u32(a, b, c, d), bytes.Bytes.u32(e, f, g, h)}
  == word.U64{bytes.Bytes.word(a, b, c, d), bytes.Bytes.word(e, f, g, h)}
  : word.U64
}:
  -y1 = bytes.Bytes.u32(a, b, c, d)
  -y2 = bytes.Bytes.u32(e, f, g, h)
  -x1 = bytes.Bytes.word(a, b, c, d)
  -x2 = bytes.Bytes.word(e, f, g, h)
  -P1 = {
    z => {word.U64{y1, y2} == word.U64{z, y2} : word.U64} : U32 -> Type
  }
  -P2 = {
    z => {word.U64{y1, y2} == word.U64{x1, z} : word.U64} : U32 -> Type
  }
  q = Equal.move(
    U32, P1, y1, x1, Equal.sym(U32, x1, y1, Bytes.word_is(a, b, c, d)), {==}
  )
  Equal.move(
    U32, P2, y2, x2, Equal.sym(U32, x2, y2, Bytes.word_is(e, f, g, h)), q
  )

# The number that Reader.u64 makes of a number's own eight bytes (two
# numbers by Bytes.word) is that number (as word.U64.from_bytes:
# U64.bytes_back).
def U64.word.of(v: word.Vec(word.Byte, 8n)) -> word.U64:
  match v:
    case (a, (b, (c, (d, (e, (f, (g, (h, Unit{})))))))):
      word.U64{bytes.Bytes.word(a, b, c, d), bytes.Bytes.word(e, f, g, h)}

def U64.word.of_is(v: word.Vec(word.Byte, 8n)) -> {
  U64.word.of(v) == word.U64.from_bytes(v) : word.U64
}:
  match v:
    case (a, (b, (c, (d, (e, (f, (g, (h, Unit{})))))))):
      -y1 = bytes.Bytes.u32(a, b, c, d)
      -y2 = bytes.Bytes.u32(e, f, g, h)
      -x1 = bytes.Bytes.word(a, b, c, d)
      -x2 = bytes.Bytes.word(e, f, g, h)
      -P1 = {
        z => {word.U64{z, y2} == word.U64{y1, y2} : word.U64} : U32 -> Type
      }
      -P2 = {
        z => {word.U64{x1, z} == word.U64{y1, y2} : word.U64} : U32 -> Type
      }
      q = Equal.move(
        U32, P1, y1, x1, Equal.sym(U32, x1, y1, Bytes.word_is(a, b, c, d)),
        {==}
      )
      Equal.move(
        U32, P2, y2, x2, Equal.sym(U32, x2, y2, Bytes.word_is(e, f, g, h)), q
      )

def U64.word.back(+x: word.U64) -> {
  U64.word.of(word.U64.bytes(x)) == x : word.U64
}:
  -v = word.U64.bytes(x)
  Equal.trans(
    word.U64, U64.word.of(v), word.U64.from_bytes(v), x,
    U64.word.of_is(word.U64.bytes(x)), U64.bytes_back(x)
  )

# Hash
# ----

def Hash.same(
  -a: word.U64,
  -b: word.U64,
  -c: word.U64,
  -d: word.U64,
  -e: word.U64,
  -f: word.U64,
  -g: word.U64,
  -h: word.U64,
  i: {a == e : word.U64},
  j: {b == f : word.U64},
  k: {c == g : word.U64},
  l: {d == h : word.U64}
) -> {hash.Hash{a, b, c, d} == hash.Hash{e, f, g, h} : hash.Hash}:
  %i : {hash.Hash{a, b, c, d} == hash.Hash{_, f, g, h} : hash.Hash}
  %j : {hash.Hash{a, b, c, d} == hash.Hash{a, _, g, h} : hash.Hash}
  %k : {hash.Hash{a, b, c, d} == hash.Hash{a, b, _, h} : hash.Hash}
  %l : {hash.Hash{a, b, c, d} == hash.Hash{a, b, c, _} : hash.Hash}
  {==}

# A hash pushed is the hash read, and what came after it is left to read.
def hash_read(+h: hash.Hash, +rest: bytes.Bytes) -> (
  -pushed: bytes.Bytes = hash.Bytes.push_hash(bytes.BNil{}, h)
  -reader: bytes.Reader = bytes.Left{bytes.Bytes.push(pushed, rest)}
  -result: hash.Hash & bytes.Reader = (h, bytes.Left{rest})
  {hash.Reader.hash()(reader) == result : hash.Hash & bytes.Reader}
):
  match h:
    case hash.Hash{i, j, k, l}:
      match i j:
        case word.U64{U32{+a}, U32{+b}} word.U64{U32{+c}, U32{+d}}:
          match k l:
            case word.U64{U32{+e}, U32{+f}} word.U64{U32{+g}, U32{+v}}:
              +i = {word.U64{U32{a}, U32{b}} : word.U64}
              +j = {word.U64{U32{c}, U32{d}} : word.U64}
              +k = {word.U64{U32{e}, U32{f}} : word.U64}
              +l = {word.U64{U32{g}, U32{v}} : word.U64}
              -m = U64.word.of(word.U64.bytes(i))
              -n = U64.word.of(word.U64.bytes(j))
              -o = U64.word.of(word.U64.bytes(k))
              -p = U64.word.of(word.U64.bytes(l))
              -T = hash.Hash & bytes.Reader
              q = U64.word.back(i)
              r = U64.word.back(j)
              s = U64.word.back(k)
              t = U64.word.back(l)
              u = Hash.same(m, n, o, p, i, j, k, l, q, r, s, t)
              Equal.cong(
                hash.Hash,
                T,
                y => (y, bytes.Left{rest}),
                hash.Hash{m, n, o, p},
                hash.Hash{i, j, k, l},
                u
              )

# A hash pushed is read by the step that reads one, and what reads after
# it reads on with that hash.
def Read.hash_bind(
  -B: Type,
  -f: hash.Hash -> bytes.Read(B),
  +h: hash.Hash,
  +rest: bytes.Bytes
) -> {
  f(h)(bytes.Left{rest})
  == bytes.Read.bind(hash.Hash, B, hash.Reader.hash(), f)(
    bytes.Left{bytes.Bytes.push(hash.Bytes.push_hash(bytes.BNil{}, h), rest)}
  )
  : B & bytes.Reader
}:
  -pushed = hash.Bytes.push_hash(bytes.BNil{}, h)
  Read.bind_back(
    hash.Hash,
    B,
    hash.Reader.hash(),
    f,
    bytes.Left{bytes.Bytes.push(pushed, rest)},
    h,
    bytes.Left{rest},
    hash_read(h, rest)
  )

# A hash pushed after bytes is those bytes, then the hash's own.
def Bytes.push_hash_after(+b: bytes.Bytes, h: hash.Hash) -> {
  bytes.Bytes.push(b, hash.Bytes.push_hash(bytes.BNil{}, h))
  == hash.Bytes.push_hash(b, h)
  : bytes.Bytes
}:
  {==}

# A hash's bytes, then more, are the hash put before them.
def Bytes.put_hash_after(h: hash.Hash, -rest: bytes.Bytes) -> {
  bytes.Bytes.push(hash.Bytes.put_hash(h, bytes.BNil{}), rest)
  == hash.Bytes.put_hash(h, rest)
  : bytes.Bytes
}:
  match h:
    case hash.Hash{i, j, k, l}:
      -B = bytes.Bytes
      -c = bytes.Bytes.push
      -n = {bytes.BNil{} : B}
      +x = bytes.Bytes.from_vec(8n, word.U64.bytes(i))
      +y = bytes.Bytes.from_vec(8n, word.U64.bytes(j))
      +z = bytes.Bytes.from_vec(8n, word.U64.bytes(k))
      +w = bytes.Bytes.from_vec(8n, word.U64.bytes(l))
      -a = c(x, c(y, c(z, c(w, rest))))
      %Bytes.push_assoc(x, c(y, c(z, c(w, n))), rest) : {_ == a : B}
      %Bytes.push_assoc(y, c(z, c(w, n)), rest) : {c(x, _) == a : B}
      %Bytes.push_assoc(z, c(w, n), rest) : {c(x, c(y, _)) == a : B}
      %Bytes.push_assoc(w, n, rest) : {c(x, c(y, c(z, _))) == a : B}
      {==}

# The hash that 32 bytes are: its four numbers, of 8 bytes each.
def Hash.from_bytes(+v: word.Vec(word.Byte, 32n)) -> hash.Hash:
  a = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 24n, v))
  +v = word.Vec.tail(word.Byte, 8n, 24n, v)
  b = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 16n, v))
  +v = word.Vec.tail(word.Byte, 8n, 16n, v)
  c = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 8n, v))
  d = word.U64.from_bytes(word.Vec.tail(word.Byte, 8n, 8n, v))
  hash.Hash{a, b, c, d}

# The reading of a hash as it was first written: the next 32 bytes are
# taken, and the hash is theirs, or of zeros where there are none.
def Reader.hash.go(p: bytes.Bytes & bytes.Reader) -> hash.Hash & bytes.Reader:
  (b, r) = p
  (Hash.from_bytes(bytes.Bytes.vec(32n, b)), r)

# A hash is read as that reading reads it, also where 32 bytes are not
# left: by each count of bytes that a reader may have, up to 32.
def Reader.hash_same(r: bytes.Reader) -> {
  Reader.hash.go(bytes.Reader.take(r, 32n))
  == hash.Reader.hash()(r)
  : (hash.Hash & bytes.Reader)
}:
  match r:
    case bytes.Over{}:
      {==}
    case bytes.Left{bytes.BNil{}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BNil{}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BNil{}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2,
      bytes.BNil{}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BNil{}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BNil{}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BNil{}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BNil{}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BNil{}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BNil{}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BNil{}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BNil{}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BNil{}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BNil{}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BNil{}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14,
      bytes.BNil{}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BNil{}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BNil{}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BNil{}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26, bytes.BCon{a27,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26, bytes.BCon{a27,
      bytes.BCon{a28, bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26, bytes.BCon{a27,
      bytes.BCon{a28, bytes.BCon{a29,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26, bytes.BCon{a27,
      bytes.BCon{a28, bytes.BCon{a29, bytes.BCon{a30,
      bytes.BNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      {==}
    case bytes.Left{bytes.BCon{a0, bytes.BCon{a1, bytes.BCon{a2, bytes.BCon{a3,
      bytes.BCon{a4, bytes.BCon{a5, bytes.BCon{a6, bytes.BCon{a7,
      bytes.BCon{a8, bytes.BCon{a9, bytes.BCon{a10, bytes.BCon{a11,
      bytes.BCon{a12, bytes.BCon{a13, bytes.BCon{a14, bytes.BCon{a15,
      bytes.BCon{a16, bytes.BCon{a17, bytes.BCon{a18, bytes.BCon{a19,
      bytes.BCon{a20, bytes.BCon{a21, bytes.BCon{a22, bytes.BCon{a23,
      bytes.BCon{a24, bytes.BCon{a25, bytes.BCon{a26, bytes.BCon{a27,
      bytes.BCon{a28, bytes.BCon{a29, bytes.BCon{a30, bytes.BCon{a31,
      t}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      -T = hash.Hash & bytes.Reader
      -u0 = {
        word.U64{bytes.Bytes.u32(a0, a1, a2, a3), bytes.Bytes.u32(a4, a5, a6, a7)}
        : word.U64
      }
      -w0 = {
        word.U64{bytes.Bytes.word(a0, a1, a2, a3), bytes.Bytes.word(a4, a5, a6, a7)}
        : word.U64
      }
      -u1 = {
        word.U64{bytes.Bytes.u32(a8, a9, a10, a11), bytes.Bytes.u32(a12, a13, a14, a15)}
        : word.U64
      }
      -w1 = {
        word.U64{bytes.Bytes.word(a8, a9, a10, a11), bytes.Bytes.word(a12, a13, a14, a15)}
        : word.U64
      }
      -u2 = {
        word.U64{bytes.Bytes.u32(a16, a17, a18, a19), bytes.Bytes.u32(a20, a21, a22, a23)}
        : word.U64
      }
      -w2 = {
        word.U64{bytes.Bytes.word(a16, a17, a18, a19), bytes.Bytes.word(a20, a21, a22, a23)}
        : word.U64
      }
      -u3 = {
        word.U64{bytes.Bytes.u32(a24, a25, a26, a27), bytes.Bytes.u32(a28, a29, a30, a31)}
        : word.U64
      }
      -w3 = {
        word.U64{bytes.Bytes.word(a24, a25, a26, a27), bytes.Bytes.word(a28, a29, a30, a31)}
        : word.U64
      }
      u = Hash.same(
        u0, u1, u2, u3, w0, w1, w2, w3,
        U64.words_is(a0, a1, a2, a3, a4, a5, a6, a7),
        U64.words_is(a8, a9, a10, a11, a12, a13, a14, a15),
        U64.words_is(a16, a17, a18, a19, a20, a21, a22, a23),
        U64.words_is(a24, a25, a26, a27, a28, a29, a30, a31)
      )
      Equal.cong(
        hash.Hash,
        T,
        y => (y, bytes.Left{t}),
        hash.Hash{u0, u1, u2, u3},
        hash.Hash{w0, w1, w2, w3},
        u
      )

# The bytes of the hash of 32 bytes are those bytes.
def Hash.from_back(v: word.Vec(word.Byte, 32n)) -> {
  bytes.Bytes.from_vec(32n, v)
  == hash.Bytes.push_hash(bytes.BNil{}, Hash.from_bytes(v))
  : bytes.Bytes
}:
  (a0, v) = v
  (a1, v) = v
  (a2, v) = v
  (a3, v) = v
  (a4, v) = v
  (a5, v) = v
  (a6, v) = v
  (a7, v) = v
  (a8, v) = v
  (a9, v) = v
  (a10, v) = v
  (a11, v) = v
  (a12, v) = v
  (a13, v) = v
  (a14, v) = v
  (a15, v) = v
  (a16, v) = v
  (a17, v) = v
  (a18, v) = v
  (a19, v) = v
  (a20, v) = v
  (a21, v) = v
  (a22, v) = v
  (a23, v) = v
  (a24, v) = v
  (a25, v) = v
  (a26, v) = v
  (a27, v) = v
  (a28, v) = v
  (a29, v) = v
  (a30, v) = v
  (a31, v) = v
  match v:
    case Unit{}:
      -B = bytes.Bytes
      -V = word.Vec(word.Byte, 8n)
      +i = {(a0, (a1, (a2, (a3, (a4, (a5, (a6, (a7, Unit{})))))))) : V}
      +j = {(a8, (a9, (a10, (a11, (a12, (a13, (a14, (a15, Unit{})))))))) : V}
      +k = {(a16, (a17, (a18, (a19, (a20, (a21, (a22, (a23, Unit{})))))))) : V}
      +l = {(a24, (a25, (a26, (a27, (a28, (a29, (a30, (a31, Unit{})))))))) : V}
      -f = {x => bytes.Bytes.from_vec(8n, x) : V -> B}
      -p = bytes.Bytes.push
      -c = {w => x => y => z => p(p(p(f(w), f(x)), f(y)), f(z)) : V -> V -> V -> V -> B}
      -m = {x => word.U64.bytes(word.U64.from_bytes(x)) : V -> V}
      -r = hash.Bytes.push_hash(
        bytes.BNil{},
        Hash.from_bytes(
          (a0, (a1, (a2, (a3, (a4, (a5, (a6, (a7, (a8, (a9, (a10, (a11, (a12, (a13, (a14, (a15, (a16, (a17, (a18, (a19, (a20, (a21, (a22, (a23, (a24, (a25, (a26, (a27, (a28, (a29, (a30, (a31, Unit{}))))))))))))))))))))))))))))))))
        )
      )
      %U64.from_back(i) : {c(_, j, k, l) == r : B}
      %U64.from_back(j) : {c(m(i), _, k, l) == r : B}
      %U64.from_back(k) : {c(m(i), m(j), _, l) == r : B}
      %U64.from_back(l) : {c(m(i), m(j), m(k), _) == r : B}
      {==}

# If the reading of a hash from bytes d gave h and left `rest`, d is h's
# bytes, then `rest`; `has` is whether d has 32 bytes.
def Reader.hash_if_one(
  has: Bool,
  +d: bytes.Bytes,
  -h: hash.Hash,
  -rest: bytes.Bytes
) -> (
  {bytes.Bytes.has(32n, d) == has : Bool} ->
  {
    Reader.hash.go(bytes.Reader.take.if(d, 32n, has))
    == (h, bytes.Left{rest})
    : (hash.Hash & bytes.Reader)
  } ->
  {
    d
    == bytes.Bytes.push(hash.Bytes.push_hash(bytes.BNil{}, h), rest)
    : bytes.Bytes
  }
):
  match has:
    case False{}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -u = hash.Bytes.push_hash(bytes.BNil{}, h)
      -G = {d == bytes.Bytes.push(u, rest) : B}
      -x = Hash.from_bytes(bytes.Bytes.vec(32n, bytes.BNil{}))
      -o = {bytes.Over{} : R}
      -l = {bytes.Left{rest} : R}
      p => e => Pair.same(hash.Hash, R, x, o, h, l, G)(e)(
        f => g => Empty.absurd(G, Reader.clash(rest, g))
      )
    case True{}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -H = hash.Hash
      -n = {y => hash.Bytes.push_hash(bytes.BNil{}, y) : H -> B}
      -c = bytes.Bytes.push
      -G = {d == c(n(h), rest) : B}
      -k = bytes.Bytes.drop(32n, d)
      +v = bytes.Bytes.vec(32n, bytes.Bytes.take(32n, d))
      -x = Hash.from_bytes(v)
      -i = {bytes.Left{k} : R}
      -l = {bytes.Left{rest} : R}
      p => e => Pair.same(H, R, x, i, h, l, G)(e)(
        f => g =>
          %Reader.left_same(k, rest, g) : {d == c(n(h), _) : B}
          %f : {d == c(n(_), k) : B}
          %Hash.from_back(v) : {d == c(_, k) : B}
          Bytes.has_split(32n, d)(p)
      )

# If the reading of a hash from r gave h and left bytes `rest`, r had h's
# bytes, then `rest`.
def Reader.hash_one(
  r: bytes.Reader,
  -h: hash.Hash,
  -s: bytes.Reader,
  -rest: bytes.Bytes
) -> (
  {hash.Reader.hash()(r) == (h, s) : (hash.Hash & bytes.Reader)} ->
  {s == bytes.Left{rest} : bytes.Reader} ->
  {
    r
    == bytes.Left{bytes.Bytes.push(hash.Bytes.push_hash(bytes.BNil{}, h), rest)}
    : bytes.Reader
  }
):
  match r:
    case bytes.Over{}:
      -R = bytes.Reader
      -u = hash.Bytes.push_hash(bytes.BNil{}, h)
      -a = {bytes.Left{bytes.Bytes.push(u, rest)} : R}
      -G = {bytes.Over{} == a : R}
      -x = Hash.from_bytes(bytes.Bytes.vec(32n, bytes.BNil{}))
      -o = {bytes.Over{} : R}
      -l = {bytes.Left{rest} : R}
      e => f => Pair.same(hash.Hash, R, x, o, h, s, G)(e)(
        g => j =>
          Empty.absurd(G, Reader.clash(rest, Equal.trans(R, o, s, l, j, f)))
      )
    case bytes.Left{+d}:
      -B = bytes.Bytes
      -R = bytes.Reader
      -T = hash.Hash & R
      -a = bytes.Bytes.push(hash.Bytes.push_hash(bytes.BNil{}, h), rest)
      -i = {bytes.Left{d} : R}
      -o = {x => bytes.Left{x} : B -> R}
      e => f => Equal.cong(B, R, o, d, a, (
        g = Reader.hash_if_one(bytes.Bytes.has(32n, d), d, h, rest)({==})
        -x = Reader.hash.go(bytes.Reader.take(i, 32n))
        g((
          %f : {x == (h, _) : T}
          Equal.trans(
            T,
            x,
            hash.Reader.hash()(i),
            (h, s),
            Reader.hash_same(bytes.Left{d}),
            e
          )
        ))
      ))

# Sign
# ----

# Two bytes of the same number are one byte.
def Byte.to_nat_same(+x: word.Byte, +y: word.Byte) -> (
  {word.Byte.to_nat(x) == word.Byte.to_nat(y) : Nat} ->
  {x == y : word.Byte}
):
  match x y:
    case word.Byte{v} word.Byte{w}:
      e => Equal.cong(
        Word(8n),
        word.Byte,
        z => word.Byte{z},
        v,
        w,
        Word.to_nat_same(8n, v, w)(e)
      )

# Bytes each at most the byte at its place sum to at most the others' sum.
def Hash.sum_le(
  +n: Nat,
  +a: word.Vec(word.Byte, n),
  +b: word.Vec(word.Byte, n)
) -> (
  {Bytes.under(n, a, b) == True{} : Bool} ->
  {Nat.is_le(sign.Hash.sum.go(n, a), sign.Hash.sum.go(n, b)) == True{} : Bool}
):
  match n:
    case 0n:
      e => {==}
    case 1n+p:
      (x, s) = a
      (y, t) = b
      +i = word.Byte.to_nat(x)
      +j = word.Byte.to_nat(y)
      +k = sign.Hash.sum.go(p, s)
      +l = sign.Hash.sum.go(p, t)
      -under = Bytes.under(p, s, t)
      -R = {Nat.is_le(Nat.add(i, k), Nat.add(j, l)) == True{} : Bool}
      e => Bool.and_both(Nat.is_le(i, j), under, R)(e)(
        f => g => Nat.le_sum(i, j, k, l)(f)(Hash.sum_le(p, s, t)(g))
      )

# The client soaks the bytes under four as the law does.
def Hash.soak.end_is(data: bytes.Bytes, -i: U32, -a: Array<U32>) -> {
  hash.Hash.soak.end(s => hash.Hash.out(s), data, i, a)
  == Laws.soak.end(data, i, a) : hash.Hash
}:
  match data:
    case bytes.BNil{}:
      {==}
    case bytes.BCon{h, t}:
      -s = hash.Keccak.byte(a, i, word.Byte.to_u32(h))
      Hash.soak.end_is(t, (i + 1 : U32), s)

# The client soaks the bytes as the law does: number by number, block by
# block.
def Hash.soak.is(data: bytes.Bytes, left: Nat, -i: U32, -a: Array<U32>) -> {
  hash.Hash.soak(s => hash.Hash.out(s), data, left, i, a)
  == Laws.soak(data, left, i, a) : hash.Hash
}:
  match data left:
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 0n:
      -s = hash.Keccak.mix(a[33], 33, bytes.Bytes.u32(b, c, d, e))
      -P = {
        z => {
          hash.Hash.soak(
            s => hash.Hash.out(s), t, 33n, 0,
            hash.Keccak.keccak(hash.Keccak.mix(a[33], 33, z))
          )
          == Laws.soak(t, 33n, 0, hash.Keccak.keccak(s)) : hash.Hash
        } : U32 -> Type
      }
      -u = bytes.Bytes.u32(b, c, d, e)
      -w = bytes.Bytes.word(b, c, d, e)
      Equal.move(
        U32, P, u, w, Equal.sym(U32, w, u, Bytes.word_is(b, c, d, e)),
        Hash.soak.is(t, 33n, 0, hash.Keccak.keccak(s))
      )
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 1n+p:
      -s = hash.Keccak.mix(a[i], i, bytes.Bytes.u32(b, c, d, e))
      -P = {
        z => {
          hash.Hash.soak(
            s => hash.Hash.out(s), t, p, (i + 1 : U32),
            hash.Keccak.mix(a[i], i, z)
          )
          == Laws.soak(t, p, (i + 1 : U32), s) : hash.Hash
        } : U32 -> Type
      }
      -u = bytes.Bytes.u32(b, c, d, e)
      -w = bytes.Bytes.word(b, c, d, e)
      Equal.move(
        U32, P, u, w, Equal.sym(U32, w, u, Bytes.word_is(b, c, d, e)),
        Hash.soak.is(t, p, (i + 1 : U32), s)
      )
    case bytes.BNil{} left:
      Hash.soak.end_is(bytes.BNil{}, (4 * i : U32), a)
    case bytes.BCon{b, bytes.BNil{}} left:
      Hash.soak.end_is(bytes.BCon{b, bytes.BNil{}}, (4 * i : U32), a)
    case bytes.BCon{b, bytes.BCon{c, bytes.BNil{}}} left:
      Hash.soak.end_is(
        bytes.BCon{b, bytes.BCon{c, bytes.BNil{}}}, (4 * i : U32), a
      )
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BNil{}}}} left:
      Hash.soak.end_is(
        bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BNil{}}}},
        (4 * i : U32),
        a
      )

# Hashed a times, then b times, is hashed a + b times.
# The number that Bytes.word makes of a number's own four bytes is that
# number (as word.U32.from_bytes: U32.bytes_back).
def Bytes.word.of(v: word.Vec(word.Byte, 4n)) -> U32:
  match v:
    case (a, (b, (c, (d, Unit{})))):
      bytes.Bytes.word(a, b, c, d)

def Bytes.word.of_is(v: word.Vec(word.Byte, 4n)) -> {
  Bytes.word.of(v) == word.U32.from_bytes(v) : U32
}:
  match v:
    case (a, (b, (c, (d, Unit{})))):
      Bytes.word_is(a, b, c, d)

def Bytes.word.back(+x: U32) -> {
  Bytes.word.of(word.U32.bytes(x)) == x : U32
}:
  -v = word.U32.bytes(x)
  Equal.trans(
    U32, Bytes.word.of(v), word.U32.from_bytes(v), x,
    Bytes.word.of_is(word.U32.bytes(x)), U32.bytes_back(x)
  )

# What `out` makes of the state of a hash whose eight numbers are these.
def Hash.again.of(
  out: Array<U32> -> hash.Hash,
  a: U32, b: U32, c: U32, d: U32, e: U32, f: U32, g: U32, i: U32
) -> hash.Hash:
  hash.Hash.again.with(
    out,
    hash.Hash{
      word.U64{a, b}, word.U64{c, d}, word.U64{e, f}, word.U64{g, i}
    }
  )

# The state made straight from a hash's numbers is the state that its
# 32 bytes make, slots and pads: whatever is then made of it.
def Hash.again.with.is(-out: Array<U32> -> hash.Hash, h: hash.Hash) -> {
  hash.Hash.again.with(out, h)
  == hash.Hash.soak(
    out, hash.Bytes.push_hash(bytes.BNil{}, h), 33n, 0, [0 : U32^6n]
  ) : hash.Hash
}:
  match h:
    case hash.Hash{word.U64{U32{+a}, U32{+b}}, word.U64{U32{+c}, U32{+d}}, word.U64{U32{+e}, U32{+f}}, word.U64{U32{+g}, U32{+i}}}:
      -H = hash.Hash
      +xa = {U32{a} : U32}
      +xb = {U32{b} : U32}
      +xc = {U32{c} : U32}
      +xd = {U32{d} : U32}
      +xe = {U32{e} : U32}
      +xf = {U32{f} : U32}
      +xg = {U32{g} : U32}
      +xi = {U32{i} : U32}
      -ba = Bytes.word.of(word.U32.bytes(xa))
      -bb = Bytes.word.of(word.U32.bytes(xb))
      -bc = Bytes.word.of(word.U32.bytes(xc))
      -bd = Bytes.word.of(word.U32.bytes(xd))
      -be = Bytes.word.of(word.U32.bytes(xe))
      -bf = Bytes.word.of(word.U32.bytes(xf))
      -bg = Bytes.word.of(word.U32.bytes(xg))
      -bi = Bytes.word.of(word.U32.bytes(xi))
      -l = Hash.again.of(out, xa, xb, xc, xd, xe, xf, xg, xi)
      %Equal.sym(U32, bi, xi, Bytes.word.back(xi)) : {l == Hash.again.of(out, ba, bb, bc, bd, be, bf, bg, _) : H}
      %Equal.sym(U32, bg, xg, Bytes.word.back(xg)) : {l == Hash.again.of(out, ba, bb, bc, bd, be, bf, _, xi) : H}
      %Equal.sym(U32, bf, xf, Bytes.word.back(xf)) : {l == Hash.again.of(out, ba, bb, bc, bd, be, _, xg, xi) : H}
      %Equal.sym(U32, be, xe, Bytes.word.back(xe)) : {l == Hash.again.of(out, ba, bb, bc, bd, _, xf, xg, xi) : H}
      %Equal.sym(U32, bd, xd, Bytes.word.back(xd)) : {l == Hash.again.of(out, ba, bb, bc, _, xe, xf, xg, xi) : H}
      %Equal.sym(U32, bc, xc, Bytes.word.back(xc)) : {l == Hash.again.of(out, ba, bb, _, xd, xe, xf, xg, xi) : H}
      %Equal.sym(U32, bb, xb, Bytes.word.back(xb)) : {l == Hash.again.of(out, ba, _, xc, xd, xe, xf, xg, xi) : H}
      %Equal.sym(U32, ba, xa, Bytes.word.back(xa)) : {l == Hash.again.of(out, _, xb, xc, xd, xe, xf, xg, xi) : H}
      {==}

def Hash.chain_add(a: Nat, -b: Nat, -x: hash.Hash) -> {
  sign.Hash.chain(b, sign.Hash.chain(a, x))
  == sign.Hash.chain(Nat.add(a, b), x)
  : hash.Hash
}:
  match a:
    case 0n:
      {==}
    case 1n+p:
      -y = hash.Hash.again(x)
      Hash.chain_add(p, b, y)

# Hashes pushed after bytes are those bytes, then the hashes' own.
def Bytes.push_hashes_after(
  +n: Nat,
  +b: bytes.Bytes,
  +v: word.Vec(hash.Hash, n)
) -> {
  bytes.Bytes.push(b, sign.Bytes.push_hashes(n, bytes.BNil{}, v))
  == sign.Bytes.push_hashes(n, b, v)
  : bytes.Bytes
}:
  {==}

# n hashes' bytes, then more, are the hashes put before them.
def Bytes.put_hashes_after(
  +n: Nat,
  +v: word.Vec(hash.Hash, n),
  -rest: bytes.Bytes
) -> {
  bytes.Bytes.push(sign.Bytes.put_hashes(n, v, bytes.BNil{}), rest)
  == sign.Bytes.put_hashes(n, v, rest)
  : bytes.Bytes
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      (h, t) = v
      -B = bytes.Bytes
      -c = bytes.Bytes.push
      +x = hash.Bytes.put_hash(h, bytes.BNil{})
      -y = sign.Bytes.put_hashes(p, t, bytes.BNil{})
      -a = c(x, c(y, rest))
      -put = hash.Bytes.put_hash
      -r = put(h, sign.Bytes.put_hashes(p, t, rest))
      %Bytes.put_hash_after(h, y) : {c(_, rest) == r : B}
      %Bytes.push_assoc(x, y, rest) : {_ == r : B}
      %Bytes.put_hashes_after(p, t, rest) : {a == put(h, _) : B}
      %Bytes.put_hash_after(h, c(y, rest)) : {a == _ : B}
      {==}

# n hashes pushed are the n hashes read, and what came after them is left
# to read.
def Reader.hashes_push(
  +n: Nat,
  +v: word.Vec(hash.Hash, n),
  +rest: bytes.Bytes
) -> {
  sign.Reader.hashes(n)(
    bytes.Left{
      bytes.Bytes.push(sign.Bytes.push_hashes(n, bytes.BNil{}, v), rest)
    }
  )
  == (v, bytes.Left{rest})
  : word.Vec(hash.Hash, n) & bytes.Reader
}:
  match n:
    case 0n:
      match v:
        case Unit{}:
          {==}
    case 1n+p:
      (h, t) = v
      -H = hash.Hash
      -V = word.Vec(H, p)
      -W = word.Vec(H, 1n+p)
      -T = W & bytes.Reader
      +x = hash.Bytes.push_hash(bytes.BNil{}, h)
      -y = sign.Bytes.push_hashes(p, bytes.BNil{}, t)
      +z = bytes.Bytes.push(sign.Bytes.push_hashes(p, bytes.BNil{}, t), rest)
      -c = bytes.Bytes.push
      -r = {(v, bytes.Left{rest}) : T}
      -m = sign.Reader.hashes(1n+p)
      -n = sign.Reader.hashes(p)
      -f = {u => w => bytes.Read.pure(W, (u, w)) : H -> V -> bytes.Read(W)}
      -g = {u => bytes.Read.bind(V, W, n, f(u)) : H -> bytes.Read(W)}
      -j = {bytes.Left{z} : bytes.Reader}
      -k = {bytes.Left{rest} : bytes.Reader}
      e = Reader.hashes_push(p, t, rest)
      %Bytes.put_hash_after(h, y) : {m(bytes.Left{c(_, rest)}) == r : T}
      %Bytes.push_assoc(x, y, rest) : {m(bytes.Left{_}) == r : T}
      %Read.hash_bind(W, g, h, z) : {_ == r : T}
      %Read.bind_back(V, W, n, f(h), j, t, k, e) : {_ == r : T}
      {==}

# If the reading of n hashes from r gave v and left bytes `rest`, r had
# v's bytes, then `rest`.
def Reader.hashes_one(
  +n: Nat,
  +r: bytes.Reader,
  -v: word.Vec(hash.Hash, n),
  -s: bytes.Reader,
  -rest: bytes.Bytes
) -> (
  {
    sign.Reader.hashes(n)(r) == (v, s) : (word.Vec(hash.Hash, n) & bytes.Reader)
  } ->
  {s == bytes.Left{rest} : bytes.Reader} ->
  {
    r
    == bytes.Left{
      bytes.Bytes.push(sign.Bytes.push_hashes(n, bytes.BNil{}, v), rest)
    }
    : bytes.Reader
  }
):
  match n:
    case 0n:
      -Q = bytes.Reader
      -l = {bytes.Left{rest} : Q}
      -G = {r == l : Q}
      e => f => Pair.same(Unit, Q, Unit{}, r, v, s, G)(e)(
        i => j => Equal.trans(Q, r, s, l, j, f)
      )
    case 1n+p:
      -H = hash.Hash
      -B = bytes.Bytes
      -Q = bytes.Reader
      -V = word.Vec(H, p)
      -W = word.Vec(H, 1n+p)
      -P = bytes.Read(W)
      -c = bytes.Bytes.push
      -o = {x => bytes.Left{x} : B -> Q}
      -hs = {x => sign.Bytes.push_hashes(1n+p, bytes.BNil{}, x) : W -> B}
      -f = {a => b => bytes.Read.pure(W, (a, b)) : H -> V -> P}
      -y = {(v, s) : W & Q}
      -G = {r == o(c(hs(v), rest)) : Q}
      e => g => Read.bind_two(
        H,
        V,
        W,
        hash.Reader.hash(),
        a => sign.Reader.hashes(p),
        f,
        r,
        y,
        G
      )(e)(
        +a => +q => e1 => +b => t => e2 => k =>
          Pair.same(W, Q, (a, b), t, v, s, G)(k)(
            i => j =>
              +x = hash.Bytes.push_hash(bytes.BNil{}, a)
              -z = sign.Bytes.push_hashes(p, bytes.BNil{}, b)
              l = Equal.trans(Q, t, s, o(rest), j, g)
              l = Reader.hashes_one(p, q, b, t, rest)(e2)(l)
              l = Reader.hash_one(r, a, q, c(z, rest))(e1)(l)
              %i : {r == o(c(hs(_), rest)) : Q}
              %Bytes.put_hash_after(a, z) : {r == o(c(_, rest)) : Q}
              %Bytes.push_assoc(x, z, rest) : {r == o(_) : Q}
              l
          )
      )

# The links that a secret makes of n bytes open to its n tops.
def Sign.open_make(
  n: Nat,
  -secret: hash.Hash,
  -i: U32,
  +v: word.Vec(word.Byte, n)
) -> {
  sign.Sign.open.go(n, sign.Sign.make.go(n, secret, i, v), v)
  == sign.Sign.key.go(n, secret, i)
  : word.Vec(hash.Hash, n)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      (d, t) = v
      word.Byte{w} = d
      -V = word.Vec(hash.Hash, 1n+p)
      -j = (i + 1 : U32)
      -x = sign.Sign.part(secret, i)
      +a = Word.to_nat(8n, w)
      -b = Word.to_nat(8n, Word.not(8n, w))
      -l = sign.Hash.chain(b, sign.Hash.chain(a, x))
      -o = sign.Sign.open.go(p, sign.Sign.make.go(p, secret, j, t), t)
      -k = sign.Hash.chain(255n, x)
      %Sign.open_make(p, secret, j, t) : {(l, o) == (k, _) : V}
      %Word.not_sum(8n, w) : {(l, o) == (sign.Hash.chain(_, x), o) : V}
      %Hash.chain_add(a, b, x) : {(l, o) == (_, o) : V}
      {==}

# What is left of a sum less its first part is its second.
def Nat.add_sub(a: Nat, b: Nat) -> {Nat.sub(Nat.add(a, b), a) == b : Nat}:
  match a b:
    case 0n 0n:
      {==}
    case 0n 1n+q:
      {==}
    case 1n+p b:
      Nat.add_sub(p, b)

# A byte with its bits turned is what the byte lacks to 255.
def Byte.not_lacks(d: word.Byte) -> {
  word.Byte.to_nat(word.Byte.not(d)) == Nat.sub(255n, word.Byte.to_nat(d))
  : Nat
}:
  match d:
    case word.Byte{+w}:
      +a = Word.to_nat(8n, w)
      +b = Word.to_nat(8n, Word.not(8n, w))
      %Word.not_sum(8n, w) : {b == Nat.sub(_, a) : Nat}
      Equal.sym(Nat, Nat.sub(Nat.add(a, b), a), b, Nat.add_sub(a, b))

# Hash.chain hashes again that many times.
def Hash.chain_hashed(k: Nat, -x: hash.Hash) -> {
  sign.Hash.chain(k, x) == Laws.hashed(k, x) : hash.Hash
}:
  match k:
    case 0n:
      {==}
    case 1n+p:
      -y = hash.Hash.again(x)
      Hash.chain_hashed(p, y)

# No two values of one of these types that differ are one.
def Bool.differ(e: {True{} == False{} : Bool}) -> Empty:
  %e : Bool.pick(Type, _, Unit, Empty)
  Unit{}

# If p and q hold, each holds: what follows from the two follows.
def Bool.and.both(
  p: Bool,
  -q: Bool,
  -R: Type,
  e: {True{} == Bool.and(p, q) : Bool},
  k: {True{} == p : Bool} -> {True{} == q : Bool} -> R
) -> R:
  match p:
    case True{}:
      k({==})(e)
    case False{}:
      Empty.absurd(R, Bool.differ(e))

# Nat
# ---

# Two numbers that U64.is_eq says are equal are one.
def U64.is_eq.is(
  x: word.U64, y: word.U64, e: {True{} == word.U64.is_eq(x, y) : Bool}
) -> {x == y : word.U64}:
  match x y:
    case word.U64{+a, +b} word.U64{+c, +d}:
      -B = Bool
      -i = U32.is_eq(a, c)
      -j = U32.is_eq(b, d)
      Bool.and.both(
        U32.is_eq(a, c),
        j,
        {word.U64{a, b} == word.U64{c, d} : word.U64},
        e,
        f => g => U64.same(
          a,
          b,
          c,
          d,
          U32.eq_same(a, c)(Equal.sym(B, True{}, i, f)),
          U32.eq_same(b, d)(Equal.sym(B, True{}, j, g))
        )
      )

# Hash
# ----

# Two hashes that Hash.same says are the same are one.
def Hash.same.is(
  x: hash.Hash, y: hash.Hash, e: {True{} == hash.Hash.same(x, y) : Bool}
) -> {x == y : hash.Hash}:
  match x y:
    case hash.Hash{+a, +b, +c, +d} hash.Hash{+f, +g, +h, +i}:
      -G = {hash.Hash{a, b, c, d} == hash.Hash{f, g, h, i} : hash.Hash}
      -l = word.U64.is_eq(b, g)
      -m = Bool.and(word.U64.is_eq(c, h), word.U64.is_eq(d, i))
      -o = word.U64.is_eq(d, i)
      Bool.and.both(
        Bool.and(word.U64.is_eq(a, f), word.U64.is_eq(b, g)),
        m,
        G,
        e,
        p => q => Bool.and.both(
          word.U64.is_eq(a, f),
          l,
          G,
          p,
          r => s => Bool.and.both(
            word.U64.is_eq(c, h),
            o,
            G,
            q,
            t => u => Hash.same(
              a,
              b,
              c,
              d,
              f,
              g,
              h,
              i,
              U64.is_eq.is(a, f, r),
              U64.is_eq.is(b, g, s),
              U64.is_eq.is(c, h, t),
              U64.is_eq.is(d, i, u)
            )
          )
        )
      )

def Nat.add.zero(n: Nat) -> {Nat.add(n, 0n) == n : Nat}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      %Nat.add.zero(p) : {1n+Nat.add(p, 0n) == 1n+_ : Nat}
      {==}

def Nat.add.assoc(a: Nat, -b: Nat, -c: Nat) -> {
  Nat.add(Nat.add(a, b), c) == Nat.add(a, Nat.add(b, c)) : Nat
}:
  match a:
    case 0n:
      {==}
    case 1n+p:
      %Nat.add.assoc(p, b, c) : {1n+Nat.add(Nat.add(p, b), c) == 1n+_ : Nat}
      {==}

# Signs
# -----

def Nat.le.refl(-n: Nat) -> laws.Nat.le(n, n):
  (0n, {==})

def Nat.le.succ(-n: Nat) -> laws.Nat.le(n, 1n+n):
  (1n, {==})

def Nat.le.zero(+n: Nat) -> laws.Nat.le(0n, n):
  (n, Nat.add.zero(n))

def Nat.le.sum(
  -a: Nat,
  -b: Nat,
  -c: Nat,
  -d: Nat,
  h: {Nat.add(d, a) == b : Nat},
  e: Nat,
  g: {Nat.add(e, b) == c : Nat}
) -> {Nat.add(Nat.add(e, d), a) == c : Nat}:
  %g : {Nat.add(Nat.add(e, d), a) == _ : Nat}
  %h : {Nat.add(Nat.add(e, d), a) == Nat.add(e, _) : Nat}
  Nat.add.assoc(e, d, a)

def Nat.le.trans.go(
  -a: Nat,
  -b: Nat,
  -c: Nat,
  d: Nat,
  h: {Nat.add(d, a) == b : Nat},
  +e: Nat,
  g: {Nat.add(e, b) == c : Nat}
) -> laws.Nat.le(a, c):
  (Nat.add(e, d), Nat.le.sum(a, b, c, d, h, e, g))

def Nat.le.trans(
  -a: Nat,
  -b: Nat,
  -c: Nat,
  h: laws.Nat.le(a, b),
  g: laws.Nat.le(b, c)
) -> laws.Nat.le(a, c):
  (d, h) = h
  (e, g) = g
  Nat.le.trans.go(a, b, c, d, h, e, g)

# What is left after a count is no more than what was.
def Nat.sub.le(+n: Nat, +k: Nat) -> laws.Nat.le(Nat.sub(n, k), n):
  match n k:
    case 0n _:
      Nat.le.refl(0n)
    case 1n+p 0n:
      Nat.le.refl(1n+p)
    case 1n+p 1n+q:
      less = Nat.sub.le(p, q)
      Nat.le.trans(Nat.sub(p, q), p, 1n+p, less, Nat.le.succ(p))

# The numbers after two numbers, the first no more than the second.
def Nat.le.after.eq(
  d: Nat,
  -a: Nat,
  -b: Nat,
  e: {Nat.add(d, a) == b : Nat}
) -> {Nat.add(d, 1n+a) == 1n+b : Nat}:
  %e : {Nat.add(d, 1n+a) == 1n+_ : Nat}
  Nat.add_succ(d, a)

def Nat.le.after.go(
  +d: Nat,
  -a: Nat,
  -b: Nat,
  e: {Nat.add(d, a) == b : Nat}
) -> laws.Nat.le(1n+a, 1n+b):
  (d, Nat.le.after.eq(d, a, b, e))

def Nat.le.after(-a: Nat, -b: Nat, h: laws.Nat.le(a, b)) ->
  laws.Nat.le(1n+a, 1n+b):
  (d, e) = h
  Nat.le.after.go(d, a, b, e)


# Tx.apply
# --------

# Of a Bool.if whose first arm fails: if it is Done, its second arm is.
def If.fail_left(
  c: Bool,
  -w: exec.Stop,
  -b: Unit -> Result<&2, &2, exec.Stop, exec.Land>,
  -land: exec.Land
) -> (
  {
    word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, c, u => Fail{w}, b)
    == Done{land}
    : Result<&2, &2, exec.Stop, exec.Land>
  } ->
  {b(Unit{}) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>}
):
  match c:
    case True{}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      e => Empty.absurd({b(Unit{}) == Done{land} : R}, Result.clash(&2, &2, exec.Stop, exec.Land, w, land, e))
    case False{}:
      e => e

# Of a Bool.if whose second arm fails: if it is Done, the Bool is True.
def If.done_if(
  c: Bool,
  -a: Unit -> Result<&2, &2, exec.Stop, exec.Land>,
  -w: exec.Stop,
  -land: exec.Land
) -> (
  {
    word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, c, a, u => Fail{w})
    == Done{land}
    : Result<&2, &2, exec.Stop, exec.Land>
  } ->
  {c == True{} : Bool}
):
  match c:
    case True{}:
      e => {==}
    case False{}:
      e => Empty.absurd({False{} == True{} : Bool}, Result.clash(&2, &2, exec.Stop, exec.Land, w, land, e))

# A Tx that Tx.apply.at lands met no part of the map out of memory on its
# account's walk: it is Tx.apply.go's on that account (Tx.apply's body).
def At.go(
  -net: tx.Net,
  -book: vm.Vm,
  -root: state.Tree,
  -t: tx.Tx,
  -high: word.U64,
  -from: hash.Hash,
  -key: hash.Hash,
  far: Maybe<&2, Nat>,
  -land: exec.Land
) -> (
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  -nodes: Nat = state.State.get.met(root, from)
  -toll: nanobend.Toll = nanobend.Seen.reads(state.State.get.reads(root, from), nanobend.Seen.none(), 0n)
  -entry: Maybe<&2, state.Entry> = state.State.get(root, from)
  {exec.Tx.apply.at(net, book, root, t, high, from, key, far) == Done{land} : R} ->
  {exec.Tx.apply.go(net, book, root, t, high, entry, nodes, toll) == Done{land} : R}
):
  match far:
    case Some{at}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      -nodes = state.State.get.met(root, from)
      -toll = nanobend.Seen.reads(state.State.get.reads(root, from), nanobend.Seen.none(), 0n)
      -entry = state.State.get(root, from)
      -G = {exec.Tx.apply.go(net, book, root, t, high, entry, nodes, toll) == Done{land} : R}
      e => Empty.absurd(G, Result.clash(&2, &2, exec.Stop, exec.Land, exec.Wants{at, exec.Anew{net, book, root, t, high, key}}, land, e))
    case None{}:
      e => e

# A Tx whose account is the user `key`, that Tx.apply.go lands, is one whose
# signature opens to `key` (Tx.signed): the go's last test.
def Tx.go_signed(
  +net: tx.Net,
  -book: vm.Vm,
  -root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  +work: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +link: word.Vec(hash.Hash, 32n),
  +name: hash.Hash,
  -high: word.U64,
  +key: hash.Hash,
  +coin: word.U64,
  +nodes: Nat,
  toll: nanobend.Toll,
  -land: exec.Land
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name}
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  -user: Maybe<&2, state.Entry> = Some{state.User{key, coin}}
  -go: R = exec.Tx.apply.go(net, book, root, t, high, user, nodes, toll)
  {go == Done{land} : R} -> {tx.Tx.signed(net, t, key) == True{} : Bool}
):
  match toll:
    case nanobend.Toll{owed, seen}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = exec.Tx.room(size, bytes)
      +w = word.U64.size(work)
      +o = Nat.add(owed, exec.Walk.work(nodes, 1n))
      +least = Nat.is_lt(w, exec.LEAST_WORK()) || Nat.is_lt(room, exec.LEAST_ROOM())
      +unpaid = Nat.is_lt(w, o)
      -left = Nat.sub(w, o)
      +c = tx.Tx.signed(net, t, key)
      -done = {u => exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen) : Unit -> R}
      -w3 = {exec.Why{"the signature is not of the account's key"} : exec.Stop}
      -sig = {u => word.Bool.if(R, c, done, u => Fail{w3}) : Unit -> R}
      -w2 = {exec.Why{"the work or the size is under a Tx's least"} : exec.Stop}
      -fit = {u => word.Bool.if(R, least, u => Fail{w2}, sig) : Unit -> R}
      -w1 = {exec.Why{Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")} : exec.Stop}
      +first = unpaid || word.U64.is_lt(coin, fees)
      e => If.done_if(c, done, w3, land)(
        If.fail_left(least, w2, sig, land)(If.fail_left(first, w1, fit, land)(e))
      )

# A Tx that Tx.signed says opens to `key`: its digest's sum fits, and its
# signature opens to the key.
def Tx.signed_opens(
  -from: hash.Hash,
  -next: hash.Hash,
  -fees: word.U64,
  -work: word.U64,
  -size: word.U64,
  -salt: word.U64,
  -body: bytes.Bytes,
  +s: sign.Sign,
  -name: hash.Hash,
  +key: hash.Hash,
  +digest: hash.Hash,
  fits: Bool
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  {tx.Tx.signed.by(tx.Tx.open.if(t, digest, fits), key) == True{} : Bool} ->
  {(fits, sign.Sign.open(s, digest)) == (True{}, key) : Bool & hash.Hash}
):
  match fits:
    case False{}:
      -open = sign.Sign.open(s, digest)
      -G = {(False{}, open) == (True{}, key) : Bool & hash.Hash}
      e => Empty.absurd(G, Bool.clash(e))
    case True{}:
      -H = hash.Hash
      +open = sign.Sign.open(s, digest)
      e =>
        g = Hash.same.is(open, key, Equal.sym(Bool, hash.Hash.same(open, key), True{}, e))
        Equal.cong(H, Bool & hash.Hash, x => (True{}, x), open, key, g)

def laws.tx_signed(
  net,
  book,
  root,
  from,
  next,
  fees,
  work,
  size,
  salt,
  body,
  link,
  name,
  high,
  key,
  coin,
  left,
  after,
  why,
  rest
):
  -R = Result<&2, &2, exec.Stop, exec.Land>
  +s = {sign.Sign{link} : sign.Sign}
  +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
  -land = {exec.Land{left, after, why, rest} : exec.Land}
  +digest = tx.Tx.digest(net, t)
  fits = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
  nodes = state.State.get.met(root, from)
  reads = state.State.get.reads(root, from)
  toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
  payer => lands =>
    signed = Tx.go_signed(
      net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land
    )((
      %payer : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
      At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(lands)
    ))
    Tx.signed_opens(from, next, fees, work, size, salt, body, s, name, key, digest, fits)(signed)

# The work a run leaves
# ---------------------

# What a taken cell and a signed value have left (a step: laws.Step.left).
def P.left(p: nanobend.Parts) -> Nat:
  match p:
    case nanobend.Parts{x, y, h}:
      nanobend.Heat.left(h)

def Sg.left(s: nanobend.Signed) -> Nat:
  match s:
    case nanobend.Signed{v, h}:
      nanobend.Heat.left(h)

# A heat that went cold has nothing left; else next's.
def Short.le(less: Bool, -next: nanobend.Heat, +x: Nat, h: laws.Nat.le(nanobend.Heat.left(next), x)) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.short(less, next)), x):
  match less:
    case True{}:
      Nat.le.zero(x)
    case False{}:
      h

def Far.le(far: Bool, -next: nanobend.Heat, +x: Nat, h: laws.Nat.le(nanobend.Heat.left(next), x)) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.far(far, next)), x):
  match far:
    case True{}:
      Nat.le.zero(x)
    case False{}:
      h

# A cut of k from `left` leaves at most `left`.
def Cut.le(
  +left: Nat, +k: Nat, -cells: Nat, -held: Nat, -peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen
) -> (
  -next: nanobend.Heat = nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen}
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.cut(left, k, next)), left)
):
  -next = {nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen} : nanobend.Heat}
  Short.le(Nat.is_lt(left, k), next, left, Nat.sub.le(left, k))

def H.pay(h: nanobend.Heat, +k: Nat) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.pay(h, k)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, cells, held, peak, many, most, seen}:
      Cut.le(left, k, cells, held, peak, many, most, seen)
    case nanobend.Cold{why}:
      Nat.le.zero(0n)

def H.deep(h: nanobend.Heat, +d: Nat) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.deep(h, d)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, cells, held, peak, many, +most, seen}:
      +past = Nat.is_lt(most, d)
      +cost = Nat.sub(d, most)
      -next = nanobend.Heat.cut(left, cost, nanobend.Heat{Nat.sub(left, cost), cells, held, peak, many, Bool.pick(Nat, past, d, most), seen})
      Far.le(past && Nat.is_lt(nanobend.DEEP_MOST(), d), next, left,
        Cut.le(left, cost, cells, held, peak, many, Bool.pick(Nat, past, d, most), seen))
    case nanobend.Cold{why}:
      Nat.le.zero(0n)

def H.call(last: Bool, +h: nanobend.Heat, +o: Nat, +d: Nat) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.call(last, h, o, d)), nanobend.Heat.left(h)):
  match last:
    case True{}:
      H.pay(h, Nat.add(o, nanobend.W_MAT()))
    case False{}:
      +p = nanobend.Heat.pay(h, Nat.add(o, nanobend.W_MAT()))
      Nat.le.trans(
        nanobend.Heat.left(nanobend.Heat.deep(p, d)), nanobend.Heat.left(p), nanobend.Heat.left(h),
        H.deep(p, d), H.pay(h, Nat.add(o, nanobend.W_MAT()))
      )

def H.built(+left: Nat, -cells: Nat, +held: Nat, +peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.built(left, cells, held, peak, many, most, seen)), left):
  +grows = Nat.is_eq(held, peak)
  +cost = Bool.pick(Nat, grows, nanobend.W_PEAK(), 0n)
  -top = Bool.pick(Nat, grows, 1n+peak, peak)
  Cut.le(left, cost, 1n+cells, 1n+held, top, many, most, seen)

def H.use(dup: Bool, h: nanobend.Heat, -v: nanobend.Val) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.use(dup, h, v)), nanobend.Heat.left(h)):
  match dup h:
    case True{} nanobend.Heat{left, cells, held, peak, many, most, seen}:
      Nat.le.refl(left)
    case True{} nanobend.Cold{why}:
      Nat.le.refl(0n)
    case False{} h:
      Nat.le.refl(nanobend.Heat.left(h))

def H.erase_end(+left: Nat, -cells: Nat, -peak: Nat, -most: Nat, -seen: nanobend.Seen, g: nanobend.Gone) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.erase.end(left, cells, peak, most, seen, g)), left):
  match g:
    case nanobend.Gone{+n, held, many}:
      Cut.le(left, Nat.mul(n, nanobend.W_FREE()), cells, held, peak, many, most, seen)

def H.erase(+gas: Nat, h: nanobend.Heat, +vs: List<&2, nanobend.Val>) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.erase(gas, h, vs)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, cells, +held, peak, +many, most, seen}:
      H.erase_end(left, cells, peak, most, seen, nanobend.Vals.erase(gas, vs, 0n, held, many))
    case nanobend.Cold{why}:
      Nat.le.zero(0n)

def H.read_end(+left: Nat, -cells: Nat, -held: Nat, -peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, l: nanobend.Toll) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.read.end(left, cells, held, peak, many, most, l)), left):
  match l:
    case nanobend.Toll{+work, seen}:
      Cut.le(left, work, cells, held, peak, many, most, seen)

def H.take_kept(+at: Nat, h: nanobend.Heat) ->
  laws.Nat.le(nanobend.Heat.left(nanobend.Heat.take.kept(at, h)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, cells, held, peak, many, most, +seen}:
      H.read_end(left, cells, held, peak, many, most, nanobend.Seen.read(seen, at))
    case nanobend.Cold{why}:
      Nat.le.zero(0n)

def H.take_end(
  alone: Bool, -x: nanobend.Val, -y: nanobend.Val, -at: Nat, -more: Nat, +left: Nat, -cells: Nat, -held: Nat,
  +peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen
) -> laws.Nat.le(P.left(nanobend.Heat.take.end(alone, x, y, at, more, left, cells, held, peak, many, most, seen)), left):
  match alone:
    case True{}:
      Cut.le(left, nanobend.Rung.work(peak), cells, Nat.sub(held, 1n), peak, many, most, seen)
    case False{}:
      -m = nanobend.Holds.set(many, at, Nat.sub(more, 1n))
      Cut.le(left, nanobend.Rung.work(peak), cells, held, peak, nanobend.Val.share(y, nanobend.Val.share(x, m)), most, seen)

def H.take_born(+at: Nat, -x: nanobend.Val, -y: nanobend.Val, h: nanobend.Heat) ->
  laws.Nat.le(P.left(nanobend.Heat.take.born(at, x, y, h)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, cells, held, +peak, +many, most, seen}:
      +more = nanobend.Holds.get(many, at)
      H.take_end(Nat.is_eq(more, 0n), x, y, at, more, left, cells, held, peak, many, most, seen)
    case nanobend.Cold{why}:
      Nat.le.zero(0n)

def H.took(c: nanobend.Cell, -x: nanobend.Val, -y: nanobend.Val, +h: nanobend.Heat) ->
  laws.Nat.le(P.left(nanobend.Heat.took(c, x, y, h)), nanobend.Heat.left(h)):
  match c:
    case nanobend.CKept{+at}:
      H.take_kept(at, h)
    case nanobend.CBorn{+at}:
      H.take_born(at, x, y, h)
    case nanobend.CBare{}:
      Nat.le.refl(nanobend.Heat.left(h))

def H.arm(none: Bool, -info: nanobend.Info, -x: Bool, +c: nanobend.Cell, -v: nanobend.Val, +h: nanobend.Heat) ->
  laws.Nat.le(P.left(nanobend.Heat.arm(none, info, x, c, v, h)), nanobend.Heat.left(h)):
  match none:
    case True{}:
      Nat.le.zero(nanobend.Heat.left(h))
    case False{}:
      H.took(c, v, nanobend.VOne{}, h)

def H.box(-x: Bool, -v: nanobend.Val, h: nanobend.Heat) ->
  laws.Nat.le(Sg.left(nanobend.Val.box(x, v, h)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, +cells, +held, +peak, many, most, seen}:
      H.built(left, cells, held, peak, many, most, seen)
    case nanobend.Cold{why}:
      Nat.le.refl(0n)

def H.run(h: nanobend.Heat) -> laws.Nat.le(nanobend.Heat.left(nanobend.Heat.run(h)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      Nat.le.refl(left)
    case nanobend.Cold{why}:
      Nat.le.refl(0n)

# The steps that the run's helpers make leave no more than their heat had.
def S.get_walk(
  -a: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32,
  -rest: nanobend.Val, -d: Nat, -o: Nat
) -> laws.Nat.le(laws.Step.left(nanobend.Get.walk(a, p, info, vars, size, rest, d, o)), P.left(p)):
  match p:
    case nanobend.Parts{x, y, h}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.mat_walk(
  -arm: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32,
  -rest: nanobend.Val, -d: Nat, -o: Nat
) -> laws.Nat.le(laws.Step.left(nanobend.Mat.walk(arm, p, info, vars, size, rest, d, o)), P.left(p)):
  match p:
    case nanobend.Parts{v, y, h}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.get_step(-at: U32, -a: nanobend.Term, f: nanobend.Frame, -d: Nat, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Get.step(at, a, f, d, o, h)), nanobend.Heat.left(h)):
  match f:
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VFar{k, t}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VTup{+cell, x, y}, rest}}:
      +p = nanobend.Heat.took(cell, x, y, h)
      -o2 = Nat.add(o, nanobend.W_STEP())
      Nat.le.trans(
        laws.Step.left(nanobend.Get.walk(a, p, info, vars, size, rest, d, o2)), P.left(p), nanobend.Heat.left(h),
        S.get_walk(a, p, info, vars, size, rest, d, o2), H.took(cell, x, y, h)
      )
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VNum{q1}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VInj{r1, r2, r3}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VRow{r1, r2, r3}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.mat_step(-at: U32, +a: nanobend.Term, +b: nanobend.Term, f: nanobend.Frame, -d: Nat, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Mat.step(at, a, b, f, d, o, h)), nanobend.Heat.left(h)):
  match f:
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VFar{k, t}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{+info, vars, size, nanobend.VTup{c, nanobend.VInj{+cell, +x, v}, rest}}:
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +p = nanobend.Heat.arm(nanobend.Term.is_non(arm), info, x, cell, v, h)
      -o2 = Nat.add(o, nanobend.W_MAT())
      Nat.le.trans(
        laws.Step.left(nanobend.Mat.walk(arm, p, info, vars, size, rest, d, o2)), P.left(p), nanobend.Heat.left(h),
        S.mat_walk(arm, p, info, vars, size, rest, d, o2), H.arm(nanobend.Term.is_non(arm), info, x, cell, v, h)
      )
    case nanobend.Frame{+info, vars, size, nanobend.VTup{c, nanobend.VRow{n, +bits, v}, rest}}:
      +x = nanobend.Val.bit(bits, 0n)
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +w = nanobend.Val.peel(n, bits, v)
      +p = nanobend.Heat.arm(nanobend.Term.is_non(arm), info, x, nanobend.CBare{}, w, h)
      -o2 = Nat.add(o, nanobend.W_MAT())
      Nat.le.trans(
        laws.Step.left(nanobend.Mat.walk(arm, p, info, vars, size, rest, d, o2)), P.left(p), nanobend.Heat.left(h),
        S.mat_walk(arm, p, info, vars, size, rest, d, o2), H.arm(nanobend.Term.is_non(arm), info, x, nanobend.CBare{}, w, h)
      )
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VNum{q1}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VTup{r1, r2, r3}, rest}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.var_give(dup: Bool, +v: nanobend.Val, -f: nanobend.Frame, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Var.give(dup, v, f, o, h)), nanobend.Heat.left(h)):
  match dup:
    case True{}:
      H.use(nanobend.Val.cells(v), h, v)
    case False{}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.var_end(+b: Bool, t: nanobend.Took, -info: nanobend.Info, -size: U32, -todo: nanobend.Val, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Frame.var.end(b, t, info, size, todo, o, h)), nanobend.Heat.left(h)):
  match t:
    case nanobend.Took{nanobend.Slot{+val, +mark}, vars}:
      S.var_give(U32.is_eq(mark, 2) && b, val, nanobend.Frame{info, vars, size, todo}, o, h)

def S.var(+x: U32, +b: Bool, f: nanobend.Frame, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Frame.var(x, b, f, o, h)), nanobend.Heat.left(h)):
  match f:
    case nanobend.Frame{info, +vars, size, todo}:
      +k = U32.to_nat(x)
      S.var_end(b, nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b), info, size, todo, o, h)

def S.eval_step(t: nanobend.Term, -n: Nat, f: nanobend.Frame, -d: Nat, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Eval.step(t, n, f, d, o, h)), nanobend.Heat.left(h)):
  match t:
    case nanobend.Var{at, +x, +b}:
      S.var(x, b, f, o, h)
    case nanobend.Num{at, x}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.One{at}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Non{}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Inj{q1, q2, q3}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Tup{q1, q2, q3}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Cal{q1, q2, q3, q4}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Opr{q1, q2, q3, q4}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Lam{q1, q2, q3, q4}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Uni{q1, q2}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Get{q1, q2}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Mat{q1, q2, q3}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Bod{q1, q2, q3}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Sig{q1, q2, q3, q4, q5}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.body_erase(+gas: Nat, drop: List<&2, U32>, r: nanobend.Dropped, -a: nanobend.Term, -d: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Body.erase(gas, drop, r, a, d, h)), nanobend.Heat.left(h)):
  match drop r:
    case Nil{} nanobend.Dropped{f, +vs, o}:
      H.erase(gas, h, vs)
    case Con{+i, rest} r:
      S.body_erase(gas, rest, nanobend.Body.drop(i, r), a, d, h)

def S.val_tup(-a: nanobend.Val, -b: nanobend.Val, -f: nanobend.Frame, -o: Nat, h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Val.tup(a, b, f, o, h)), nanobend.Heat.left(h)):
  match h:
    case nanobend.Heat{+left, +cells, +held, +peak, many, most, seen}:
      H.built(left, cells, held, peak, many, most, seen)
    case nanobend.Cold{why}:
      Nat.le.refl(0n)

def S.val_wrap(+gas: Nat, +n: Nat, +room: Nat, s: nanobend.Signed, +bits: U32, -f: nanobend.Frame, -o: Nat) ->
  laws.Nat.le(laws.Step.left(nanobend.Val.wrap(gas, n, room, s, bits, f, o)), Sg.left(s)):
  match gas n room s:
    case _ 0n _ nanobend.Signed{v, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case 1n+g 1n+m 0n nanobend.Signed{+v, +h}:
      +k = m
      +bit = nanobend.Val.bit(bits, k)
      +box = nanobend.Val.box(bit, v, h)
      +low = nanobend.Val.low(bits, k)
      Nat.le.trans(
        laws.Step.left(nanobend.Val.wrap(g, k, 19n, box, low, f, o)), Sg.left(box), nanobend.Heat.left(h),
        S.val_wrap(g, k, 19n, box, low, f, o), H.box(bit, v, h)
      )
    case 1n+g 1n+m 1n+r nanobend.Signed{v, +h}:
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      row = {nanobend.VRow{t, U32.shrn(bits, rest), v} : nanobend.Val}
      S.val_wrap(g, rest, Nat.sub(room, t), nanobend.Signed{row, h}, nanobend.Val.low(bits, rest), f, o)
    case 0n 1n+m room nanobend.Signed{v, h}:
      Nat.le.refl(nanobend.Heat.left(h))

def S.val_signs_row(c: nanobend.Val, +v: nanobend.Val, +n: Nat, +bits: U32, -f: nanobend.Frame, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Val.signs.row(c, v, n, bits, f, o, h)), nanobend.Heat.left(h)):
  match c:
    case nanobend.VFar{at, t}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.VOne{}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap(64n, n, room, nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()))
    case nanobend.VNum{q1}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap(64n, n, room, nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()))
    case nanobend.VTup{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap(64n, n, room, nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()))
    case nanobend.VInj{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap(64n, n, room, nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()))
    case nanobend.VRow{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap(64n, n, room, nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()))

def S.val_signs(+v: nanobend.Val, +n: Nat, +bits: U32, -f: nanobend.Frame, -o: Nat, +h: nanobend.Heat) ->
  laws.Nat.le(laws.Step.left(nanobend.Val.signs(v, n, bits, f, o, h)), nanobend.Heat.left(h)):
  match v n:
    case nanobend.VNum{+x} 1n+m:
      +k = m
      +bit = nanobend.Val.bit(bits, k)
      +box = nanobend.Val.box(bit, nanobend.VNum{x}, h)
      +low = nanobend.Val.low(bits, k)
      -o2 = Nat.add(o, nanobend.W_STEP())
      Nat.le.trans(
        laws.Step.left(nanobend.Val.wrap(64n, k, 19n, box, low, f, o2)), Sg.left(box), nanobend.Heat.left(h),
        S.val_wrap(64n, k, 19n, box, low, f, o2), H.box(bit, nanobend.VNum{x}, h)
      )
    case nanobend.VNum{q1} 0n:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)
    case nanobend.VOne{} q0:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)
    case nanobend.VTup{q1, q2, q3} q0:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)
    case nanobend.VInj{q1, q2, q3} q0:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)
    case nanobend.VRow{q1, q2, q3} q0:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)
    case nanobend.VFar{q1, q2} q0:
      S.val_signs_row(nanobend.Val.core(v), v, n, bits, f, o, h)

# What a run that ended has left: at most L.
def Ran.le(r: nanobend.Ran, +L: Nat) -> Type:
  match r:
    case nanobend.End{why}:
      Unit
    case nanobend.Has{v, h}:
      laws.Nat.le(nanobend.Heat.left(h), L)
    case nanobend.Tired{s, ks}:
      laws.Nat.le(laws.Step.left(s), L)
    case nanobend.Miss{at, t, s, ks, mg, mf}:
      laws.Nat.le(laws.Step.left(s), L)

# A run's steps from s leave at most what s had: each step's helper leaves no
# more than its heat had (the S. and H. lemmas above).
def Run.le(
  +gas: Nat, s: nanobend.Step, ks: List<&2, nanobend.Wait>, +L: Nat, hs: laws.Nat.le(laws.Step.left(s), L)
) -> Ran.le(nanobend.Term.run(gas, s, ks), L):
  match gas s ks:
    case 0n nanobend.Need{at, t, q, w} ks:
      hs
    case 1n+g nanobend.Need{at, t, q, w} ks:
      hs
    case 0n nanobend.Walk{t, f, d, o, nanobend.Cold{why}} ks:
      hs
    case 0n nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} ks:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Nil{}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr{w1, w2, w3}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr2{w1, w2}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup{w1, w2}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup2{w1}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand{w1, w2, w3}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand2{w1}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRow{w1, w2}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WWrap{w1, w2}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WCall{w1, w2, w3, w4}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRet{}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WBack{w1}, ks}:
      hs
    case 0n nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Get{at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Mat{at, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Bod{at, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Cal{at, +x, +a, b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Var{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.One{+q1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Inj{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Tup{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Num{+q1, +q2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Opr{+q1, +q2, +q3, +q4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Walk{nanobend.Sig{+q1, +q2, +q3, +q4, +q5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Sig{at, +k, +bits, +core, inj}, n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Tup{at, +a, b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Tup{at, +a, b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Opr{at, x, +a, b}, n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Cal{at, +x, +a, b}, n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      hs
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{x, a}, ks}:
      hs
    case 0n nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, ks}:
      hs
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, ks}:
      hs
    case 0n nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{a}, ks}:
      hs
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, ks}:
      hs
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, ks}:
      hs
    case 0n nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, t, info, +d}, ks}:
      hs
    case 0n nanobend.Give{v, f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, ks}:
      hs
    case 0n nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{caller}, ks}:
      hs
    case 1n+g nanobend.Walk{t, f, d, o, nanobend.Cold{why}} ks:
      Unit{}
    case 1n+g nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} ks:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Nil{}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr{w1, w2, w3}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr2{w1, w2}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup{w1, w2}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup2{w1}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand{w1, w2, w3}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand2{w1}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRow{w1, w2}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WWrap{w1, w2}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WCall{w1, w2, w3, w4}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRet{}, ks}:
      Unit{}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WBack{w1}, ks}:
      Unit{}
    case 1n+g nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, h}, ks, L, hs)
    case 1n+g nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Walk{a, nanobend.Frame.pop(f), d, o, h}, ks, L, hs)
    case 1n+g nanobend.Walk{nanobend.Get{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Get.step(at, a, f, d, o, h)
      Run.le(g, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.get_step(at, a, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Mat{+at, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Mat.step(at, a, b, f, d, o, h)
      Run.le(g, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.mat_step(at, a, b, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Bod{at, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +q = g
      +r = {nanobend.Dropped{f, Nil{}, o} : nanobend.Dropped}
      +s = nanobend.Body.erase(q, drop, r, a, d, h)
      Run.le(q, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.body_erase(q, drop, r, a, d, h), hs))
    case 1n+g nanobend.Walk{nanobend.Cal{at, +x, +a, b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +fun = nanobend.Info.fun(info, x)
      tree = Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(fun))
      wait = {nanobend.WCall{True{}, tree, nanobend.Info.call(info, fun), d} : nanobend.Wait}
      +f = {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}
      +n = nanobend.Term.hands(nanobend.Fun.head(fun), a)
      +s = nanobend.Eval.step(a, n, f, d, o, h)
      Run.le(g, s, Con{wait, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(a, n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Non{} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Var{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Var{q1, q2, q3} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.One{+q1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.One{q1} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Inj{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Inj{q1, q2, q3} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Tup{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Tup{q1, q2, q3} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Num{+q1, +q2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Num{q1, q2} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Opr{+q1, +q2, +q3, +q4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Opr{q1, q2, q3, q4} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Walk{nanobend.Sig{+q1, +q2, +q3, +q4, +q5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +t = {nanobend.Sig{q1, q2, q3, q4, q5} : nanobend.Term}
      +s = nanobend.Eval.step(t, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WRet{}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(t, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Eval{nanobend.Sig{at, +k, +bits, +core, inj}, n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      wait = Bool.pick(nanobend.Wait, nanobend.Term.is_born(core), nanobend.WWrap{k, bits}, nanobend.WRow{k, bits})
      +s = nanobend.Eval.step(core, 0n, f, d, o, h)
      Run.le(g, s, Con{wait, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(core, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Eval{nanobend.Tup{at, +a, b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Eval.step(a, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WTup{b, d}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(a, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Eval{nanobend.Tup{at, +a, b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +o2 = Nat.add(o, nanobend.W_STEP())
      +s = nanobend.Eval.step(a, 0n, f, d, o2, h)
      Run.le(g, s, Con{nanobend.WHand{b, r, d}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(a, 0n, f, d, o2, h), hs))
    case 1n+g nanobend.Eval{nanobend.Opr{at, x, +a, b}, n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Eval.step(a, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WOpr{x, b, d}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(a, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Eval{nanobend.Cal{at, +x, +a, b}, n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +fun = nanobend.Info.fun(info, x)
      tree = Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(fun))
      wait = {nanobend.WCall{False{}, tree, nanobend.Info.call(info, fun), Nat.add(d, nanobend.Info.weight(info))} : nanobend.Wait}
      +f = {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}
      +n = nanobend.Term.hands(nanobend.Fun.head(fun), a)
      +s = nanobend.Eval.step(a, n, f, d, o, h)
      Run.le(g, s, Con{wait, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(a, n, f, d, o, h), hs))
    case 1n+g nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      hs
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +cost = nanobend.Oper.work(x)
      +o2 = Nat.add(o, cost)
      +s = nanobend.Eval.step(b, 0n, f, d, o2, h)
      Run.le(g, s, Con{nanobend.WOpr2{x, v}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(b, 0n, f, d, o2, h), hs))
    case 1n+g nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{x, a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, h}, ks, L, hs)
    case 1n+g nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Eval.step(b, 0n, f, d, o, h)
      Run.le(g, s, Con{nanobend.WTup2{v}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(b, 0n, f, d, o, h), hs))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +o2 = Nat.add(o, nanobend.W_STEP())
      +s = nanobend.Val.tup(a, v, f, o2, h)
      Run.le(g, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.val_tup(a, v, f, o2, h), hs))
    case 1n+g nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Eval.step(b, r, f, d, o, h)
      Run.le(g, s, Con{nanobend.WHand2{v}, ks}, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.eval_step(b, r, f, d, o, h), hs))
    case 1n+g nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{nanobend.VTup{nanobend.CBare{}, a, v}, f, o, h}, ks, L, hs)
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +s = nanobend.Val.signs(v, n, bits, f, o, h)
      Run.le(g, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.val_signs(v, n, bits, f, o, h), hs))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +sg = {nanobend.Signed{v, h} : nanobend.Signed}
      +s = nanobend.Val.wrap(64n, n, nanobend.CHAIN(), sg, bits, f, o)
      Run.le(g, s, ks, L, Nat.le.trans(laws.Step.left(s), nanobend.Heat.left(h), L, S.val_wrap(64n, n, nanobend.CHAIN(), sg, bits, f, o), hs))
    case 1n+g nanobend.Give{v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, t, info, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      callee = {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})} : nanobend.Frame}
      +h2 = nanobend.Heat.call(last, h, o, d)
      Run.le(g, nanobend.Walk{t, callee, d, 0n, h2}, nanobend.Wait.back(last, f, ks), L, Nat.le.trans(nanobend.Heat.left(h2), nanobend.Heat.left(h), L, H.call(last, h, o, d), hs))
    case 1n+g nanobend.Give{v, f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +h2 = nanobend.Heat.pay(h, o)
      Run.le(g, nanobend.Give{v, f, 0n, h2}, ks, L, Nat.le.trans(nanobend.Heat.left(h2), nanobend.Heat.left(h), L, H.pay(h, o), hs))
    case 1n+g nanobend.Give{v, f, o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{caller}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      Run.le(g, nanobend.Give{v, caller, o, h}, ks, L, hs)

# A run's rounds after the first leave at most L, as the first.
def Far.run(+far: Nat, r: nanobend.Ran, +L: Nat, h: Ran.le(r, L)) -> Ran.le(nanobend.Fun.run(far, r), L):
  match far r:
    case 1n+f nanobend.Tired{+s, +ks}:
      Far.run(f, nanobend.Term.run(nanobend.GAS(), s, ks), L, Run.le(nanobend.GAS(), s, ks, L, h))
    case 0n nanobend.Tired{s, ks}:
      h
    case far nanobend.End{why}:
      h
    case far nanobend.Has{v, heat}:
      h
    case far nanobend.Miss{at, t, s, ks, mg, mf}:
      h

# What Fun.call.end says of a run that ended within L.
def Within.end(r: nanobend.Ran, -L: Nat, h: Ran.le(r, L)) ->
  laws.Run.within(nanobend.Fun.call.end(r), L):
  match r:
    case nanobend.End{why}:
      Unit{}
    case nanobend.Has{v, heat}:
      h
    case nanobend.Tired{s, ks}:
      Unit{}
    case nanobend.Miss{at, t, s, ks, mg, mf}:
      h

# What a step has left, with a far value read in its place: the same.
def S.fill_left(s: nanobend.Step, -v: nanobend.Val) ->
  laws.Nat.le(laws.Step.left(nanobend.Step.fill(s, v)), laws.Step.left(s)):
  match s:
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VTup{c, x, rest}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VNum{q1}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Eval{t, n, f, d, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Give{x, f, o, h}:
      Nat.le.refl(nanobend.Heat.left(h))
    case nanobend.Need{at, t, q, w}:
      Nat.le.refl(laws.Step.left(q))

# A call ends within its heat.
def Call.within(f: nanobend.Fun, +arg: nanobend.Val, +heat: nanobend.Heat) ->
  laws.Run.within(nanobend.Fun.call(f, arg, heat), nanobend.Heat.left(heat)):
  match f:
    case nanobend.Fun{+name, +a, +r, +tree, +form, +book, +entry}:
      +f = {nanobend.Fun{name, a, r, tree, form, book, entry} : nanobend.Fun}
      +L = nanobend.Heat.left(heat)
      info = {nanobend.Info{nanobend.Fun.name(f), nanobend.Fun.home(f, word.Tip{}), nanobend.Fun.size(f)} : nanobend.Info}
      home = {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(arg, nanobend.VOne{})} : nanobend.Frame}
      +h = nanobend.Heat.run(heat)
      +s = {nanobend.Walk{nanobend.Fun.tree(f), home, 0n, 0n, h} : nanobend.Step}
      +first = nanobend.Term.run(nanobend.GAS(), s, Nil{})
      +far = nanobend.Fun.run(nanobend.FAR(), first)
      Within.end(far, L, Far.run(nanobend.FAR(), first, L, Run.le(nanobend.GAS(), s, Nil{}, L, H.run(heat))))

# A run that goes on from a stop for a far cell ends within what it had there.
def Resume.within(+at: Nat, +t: U32, +s: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat, +v: nanobend.Val) ->
  laws.Run.within(nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, v), laws.Step.left(s)):
  +L = laws.Step.left(s)
  +q = nanobend.Step.fill(s, v)
  +first = nanobend.Term.run(mg, q, ks)
  +far = nanobend.Fun.run(mf, first)
  Within.end(far, L, Far.run(mf, first, L, Run.le(mg, q, ks, L, S.fill_left(s, v))))

def laws.work_bound(f, arg, heat, at, t, s, ks, mg, mf, v):
  (Call.within(f, arg, heat), Resume.within(at, t, s, ks, mg, mf, v))


# The work a Tx's body leaves
# ---------------------------

# e has at most L work left.
def W(e: exec.Exec, L: Nat) -> Type:
  laws.Nat.le(exec.Exec.work(e), L)

# What a step of a body gave has at most L work left, if it gave.
def RW(r: Result<&2, &2, exec.Stop, exec.Exec>, +L: Nat) -> Type:
  match r:
    case Fail{why}:
      Unit
    case Done{e}:
      W(e, L)

# Of a Bool.pick, what holds of each holds of it.
def Pick.both(
  -A: Type, c: Bool, -x: A, -y: A, -P: A -> Type, px: P(x), py: P(y)
) -> P(Bool.pick(A, c, x, y)):
  match c:
    case True{}:
      px
    case False{}:
      py

# A step and the steps after it, each keeping at most L.
def RW.bind(
  r: Result<&2, &2, exec.Stop, exec.Exec>,
  -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  -L: Nat,
  hr: RW(r, L),
  hk: @e: exec.Exec -> W(e, L) -> RW(k(e), L)
) -> RW(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, r, k), L):
  match r:
    case Fail{why}:
      Unit{}
    case Done{e}:
      hk(e)(hr)

# Of a Bool.if of steps, what holds of each holds of it.
def RW.if(
  c: Bool,
  -a: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -b: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -L: Nat,
  ha: RW(a(Unit{}), L),
  hb: RW(b(Unit{}), L)
) -> RW(word.Bool.if(Result<&2, &2, exec.Stop, exec.Exec>, c, a, b), L):
  match c:
    case True{}:
      ha
    case False{}:
      hb

# The changes of an Exec that leave its heat.
def W.give(e: exec.Exec, -v: nanobend.Val, -L: Nat, h: W(e, L)) -> W(exec.Exec.give(e, v), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.root(e: exec.Exec, -t: state.Tree, -L: Nat, h: W(e, L)) -> W(exec.Exec.root(e, t), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.wait(e: exec.Exec, -w: List<&2, exec.Call>, -L: Nat, h: W(e, L)) -> W(exec.Exec.wait(e, w), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.call_end(e: exec.Exec, -L: Nat, h: W(e, L)) -> W(exec.Exec.call.end(e), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.defn_put(e: exec.Exec, -b: vm.Vm, -m: Nat, -L: Nat, h: W(e, L)) -> W(exec.Exec.defn.put(e, b, m), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.send_into(
  e: exec.Exec, -coin: word.U64, -argm: nanobend.Val, -into: exec.Call, -L: Nat, h: W(e, L)
) -> W(exec.Exec.send.into(e, coin, argm, into), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      h

def W.born(e: exec.Exec, -m: Nat, -L: Nat, h: W(e, L)) -> W(exec.Exec.born(e, m), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match heat:
        case nanobend.Heat{left, cells, held, peak, many, most, seen}:
          h
        case nanobend.Cold{why}:
          h

def W.seen(e: exec.Exec, -s: nanobend.Seen, -L: Nat, h: W(e, L)) ->
  W(exec.Exec.heat.put(e, nanobend.Heat.seen.put(exec.Exec.heat(e), s)), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match heat:
        case nanobend.Heat{left, cells, held, peak, many, most, seen}:
          h
        case nanobend.Cold{why}:
          h

def W.answer(+e: exec.Exec, +numbs: List<&2, word.U64>, -L: Nat, h: W(e, L)) ->
  W(exec.Exec.answer(e, numbs), L):
  -v = vm.Data.val(numbs, exec.Exec.cells(e))
  +n = List.length(&2, word.U64, numbs)
  W.give(exec.Exec.born(e, n), v, L, W.born(e, n, L, h))

def W.keep(+e: exec.Exec, -stat: nanobend.Val, -L: Nat, h: W(e, L)) -> W(exec.Exec.keep(e, stat), L):
  W.wait(e, exec.Call.keep(exec.Exec.calls(e), stat), L, h)

# A pay leaves less work.
def RW.pay(e: exec.Exec, +k: Nat, -L: Nat, h: W(e, L)) -> RW(exec.Exec.pay(e, k), L):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match heat:
        case nanobend.Heat{+left, cells, held, peak, many, most, seen}:
          -R = Result<&2, &2, exec.Stop, exec.Exec>
          -e = {exec.Exec{book, root, high, nanobend.Heat{left, cells, held, peak, many, most, seen}, code, wait, main, gave, sent} : exec.Exec}
          -x = {Done{exec.Exec.left(e, Nat.sub(left, k))} : R}
          -y = {Fail{exec.Why{"out of work"}} : R}
          Pick.both(R, Nat.is_le(k, left), x, y, r => RW(r, L),
            Nat.le.trans(Nat.sub(left, k), left, L, Nat.sub.le(left, k), h), Unit{})
        case nanobend.Cold{why}:
          -R = Result<&2, &2, exec.Stop, exec.Exec>
          -e = {exec.Exec{book, root, high, nanobend.Cold{why}, code, wait, main, gave, sent} : exec.Exec}
          -x = {Done{exec.Exec.left(e, Nat.sub(0n, k))} : R}
          -y = {Fail{exec.Why{"out of work"}} : R}
          Pick.both(R, Nat.is_le(k, 0n), x, y, r => RW(r, L), h, Unit{})

def RW.pay_many(+e: exec.Exec, +price: Nat, +many: Nat, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.pay.many(e, price, many), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  RW.if(
    Nat.is_le(many, Nat.div(exec.Exec.work(e), price)),
    u => exec.Exec.pay(e, Nat.mul(many, price)),
    u => Fail{exec.Why{"out of work"}},
    L,
    RW.pay(e, Nat.mul(many, price), L, h),
    Unit{}
  )

def RW.must(+e: exec.Exec, ok: Bool, -why: String, -L: Nat, h: W(e, L)) -> RW(exec.Exec.must(e, ok, why), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  Pick.both(R, ok, Done{e}, Fail{exec.Why{why}}, r => RW(r, L), h, Unit{})

def RW.why(-what: String, r: Result<&2, &2, exec.Stop, exec.Exec>, -L: Nat, h: RW(r, L)) ->
  RW(exec.Exec.why(what, r), L):
  match r:
    case Fail{exec.Why{why}}:
      Unit{}
    case Fail{exec.Want{at, key}}:
      Unit{}
    case Fail{exec.Lack{at, lt}}:
      Unit{}
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Unit{}
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{e}:
      h

# A run of the engine leaves no more work than it had (laws.work_bound).
def RW.run_go(
  e: exec.Exec,
  r: Result<&2, &2, nanobend.Ran, nanobend.Run>,
  -then: exec.Then,
  -L: Nat,
  h: W(e, L),
  wb: laws.Run.within(r, exec.Exec.work(e))
) -> RW(exec.Exec.run.go(e, r, then), L):
  match e r:
    case exec.Exec{book, root, high, +heat, code, wait, main, gave, sent} Fail{nanobend.End{why}}:
      Unit{}
    case exec.Exec{book, root, high, +heat, code, wait, main, gave, sent} Fail{nanobend.Has{v, q}}:
      Unit{}
    case exec.Exec{book, root, high, +heat, code, wait, main, gave, sent} Fail{nanobend.Tired{q, ks}}:
      Unit{}
    case exec.Exec{book, root, high, +heat, code, wait, main, gave, sent} Fail{nanobend.Miss{at, t, q, ks, mg, mf}}:
      Unit{}
    case exec.Exec{book, root, high, +heat, code, wait, main, gave, sent} Done{nanobend.Run{v, h2}}:
      Nat.le.trans(nanobend.Heat.left(h2), nanobend.Heat.left(heat), L, wb, h)

# work_bound's first half: a call's run ends within its work (its second
# half, of a run resumed, holds for any far cell; here one stands for all).
def RW.bound(+f: nanobend.Fun, +arg: nanobend.Val, +heat: nanobend.Heat) ->
  laws.Run.within(nanobend.Fun.call(f, arg, heat), nanobend.Heat.left(heat)):
  +info = {nanobend.Info{nanobend.Fun.name(f), nanobend.Fun.home(f, word.Tip{}), nanobend.Fun.size(f)} : nanobend.Info}
  +home = {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.VOne{}} : nanobend.Frame}
  +s = {nanobend.Give{nanobend.VOne{}, home, 0n, heat} : nanobend.Step}
  -A = laws.Run.within(nanobend.Fun.call(f, arg, heat), nanobend.Heat.left(heat))
  -B = laws.Run.within(nanobend.Fun.resume(nanobend.Miss{0n, 0, s, Nil{}, 0n, 0n}, nanobend.VOne{}), laws.Step.left(s))
  Pair.fst(A, B, laws.work_bound(f, arg, heat, 0n, 0, s, Nil{}, 0n, 0n, nanobend.VOne{}))

def RW.run(+e: exec.Exec, +f: nanobend.Fun, +arg: nanobend.Val, -then: exec.Then, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.run(e, f, arg, then), L):
  +heat = exec.Exec.heat(e)
  RW.run_go(e, nanobend.Fun.call(f, arg, heat), then, L, h, RW.bound(f, arg, heat))

def RW.walk_end(+e: exec.Exec, +more: Nat, t: nanobend.Toll, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.walk.end(e, more, t), L):
  match t:
    case nanobend.Toll{+work, +seen}:
      +e2 = exec.Exec.heat.put(e, nanobend.Heat.seen.put(exec.Exec.heat(e), seen))
      RW.pay(e2, Nat.add(work, more), L, W.seen(e, seen, L, h))

def RW.walk(+e: exec.Exec, +more: Nat, +reads: List<&2, Nat>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.walk(e, more, reads), L):
  +seen = nanobend.Heat.seen(exec.Exec.heat(e))
  RW.walk_end(e, more, nanobend.Seen.reads(reads, seen, 0n), L, h)

# A walk that waits for a cell is a Fail: what holds of the walk holds of it.
def RW.near(
  -key: hash.Hash,
  far: Maybe<&2, Nat>,
  -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -L: Nat,
  h: RW(go(Unit{}), L)
) -> RW(exec.Exec.near.if(key, far, go), L):
  match far:
    case None{}:
      h
    case Some{at}:
      Unit{}

def RW.get(+e: exec.Exec, +addr: hash.Hash, -L: Nat, h: W(e, L)) -> RW(exec.Exec.get(e, addr), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +root = exec.Exec.tree(e)
  +reads = state.State.get.reads(root, addr)
  +key = state.Hash.key(addr)
  +more = exec.Walk.work(state.State.get.met(root, addr), 1n)
  -go = {u => exec.Exec.walk(e, more, reads) : Unit -> R}
  RW.near(key, state.Tree.wants(root, key), go, L, RW.walk(e, more, reads, L, h))

def W.put_end(+e: exec.Exec, +cells: Nat, -set: state.Tree, -L: Nat, h: W(e, L)) ->
  W(exec.Exec.root(exec.Exec.born(e, cells), set), L):
  W.root(exec.Exec.born(e, cells), set, L, W.born(e, cells, L, h))

def RW.put(+e: exec.Exec, +addr: hash.Hash, +entry: state.Entry, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.put(e, addr, entry), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +root = exec.Exec.tree(e)
  +reads = state.State.set.reads(root, addr)
  +more = exec.Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  +cells = state.State.set.cells(root, addr, entry)
  +set = state.State.set(root, addr, entry)
  -k = {x => Done{exec.Exec.root(exec.Exec.born(x, cells), set)} : exec.Exec -> R}
  +key = state.Hash.key(addr)
  -go = {u => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.walk(e, more, reads), k) : Unit -> R}
  RW.near(key, state.Tree.wants(root, key), go, L, RW.bind(
    exec.Exec.walk(e, more, reads), k, L, RW.walk(e, more, reads, L, h),
    +x => hx => W.put_end(x, cells, set, L, hx)
  ))

def RW.take(+e: exec.Exec, +addr: hash.Hash, -L: Nat, h: W(e, L)) -> RW(exec.Exec.take(e, addr), L):
  RW.put(e, addr, state.Busy{}, L, h)

def RW.inst_end(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +main: word.U64, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.inst.end(e, addr, coin, main), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +stat = {state.Cont{coin, main, exec.Exec.gave(e)} : state.Entry}
  -k = {x => Done{exec.Exec.answer(x, exec.Hash.numbs(addr))} : exec.Exec -> R}
  RW.bind(exec.Exec.put(e, addr, stat), k, L, RW.put(e, addr, stat, L, h),
    +x => hx => W.answer(x, exec.Hash.numbs(addr), L, hx))

def RW.call_go(+x: exec.Exec, -then: exec.Then, -L: Nat, hx: W(x, L)) -> RW(exec.Exec.call.go(x, then), L):
  +arg = exec.Exec.call.arg(x)
  +b = exec.Exec.born(x, exec.CALL_CELLS())
  RW.run(b, exec.Exec.call.code(x), arg, then, L, W.born(x, exec.CALL_CELLS(), L, hx))

# What a step does after a run keeps at most L, if the run did.
def RW.after(+r: Result<&2, &2, exec.Stop, exec.Exec>, then: exec.Then, -L: Nat, hr: RW(r, L)) ->
  RW(exec.Exec.after(r, then), L):
  match then:
    case exec.ThenInst{+addr, +coin, +main}:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -k = {x => exec.Exec.inst.end(x, addr, coin, main) : exec.Exec -> R}
      RW.bind(exec.Exec.why("Inst: ", r), k, L, RW.why("Inst: ", r, L, hr),
        +x => hx => RW.inst_end(x, addr, coin, main, L, hx))
    case exec.ThenCall{}:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -k = {x => Done{exec.Exec.call.end(x)} : exec.Exec -> R}
      RW.bind(r, k, L, hr, +x => hx => W.call_end(x, L, hx))
    case exec.ThenFirst{}:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -k = {x => Done{exec.Exec.call.end(x)} : exec.Exec -> R}
      RW.bind(r, k, L, hr, +x => hx => W.call_end(x, L, hx))

def RW.call(+e: exec.Exec, +then: exec.Then, -L: Nat, h: W(e, L)) -> RW(exec.Exec.call(e, then), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k1 = {x => exec.Exec.after(exec.Exec.call.go(x, then), then) : exec.Exec -> R}
  RW.bind(exec.Exec.pay(e, exec.WORK_CALL()), k1, L, RW.pay(e, exec.WORK_CALL(), L, h),
    +x => hx => RW.after(exec.Exec.call.go(x, then), then, L, RW.call_go(x, then, L, hx))
  )

# A step that reads a value in memory: what holds of the step holds of it.
def RW.near_val(
  r: Result<&2, &2, exec.Stop, Unit>,
  -k: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -L: Nat,
  hk: RW(k(Unit{}), L)
) -> RW(Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, r, k), L):
  match r:
    case Fail{s}:
      Unit{}
    case Done{Unit{}}:
      hk

def RW.inst_go(
  +e: exec.Exec, +main: word.U64, +init: word.U64, +salt: word.U64, +argm: nanobend.Val, -L: Nat, h: W(e, L)
) -> RW(exec.Exec.inst.go(e, main, init, salt, argm), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -E = exec.Exec
  +book = exec.Exec.book(e)
  +size = word.U64.from_u32(nanobend.Book.size(book))
  +known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
  +d = nanobend.Book.def(book, word.U64.lo(init))
  +stat = vm.Def.main(book, nanobend.Book.def(book, word.U64.lo(main)))
  +fits = exec.Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(exec.Exec.self(e), salt)
  +at = state.State.get(exec.Exec.tree(e), addr)
  +fun = nanobend.Def.fun(d)
  +w1 = {"Inst: the Book has no such entry" : String}
  +w2 = {"Inst: not a main and the init of its state" : String}
  +w3 = {"Inst: the address is taken" : String}
  +then = {exec.ThenInst{addr, exec.Exec.inst.coin(at), main} : exec.Then}
  -k5 = {x => exec.Exec.after(exec.Exec.run(x, fun, argm, then), then) : E -> R}
  -k4 = {x => Result.bind(&2, &2, exec.Stop, E, E, exec.Exec.must(x, exec.Exec.inst.free(at), w3), k5) : E -> R}
  -k3 = {x => Result.bind(&2, &2, exec.Stop, E, E, exec.Exec.must(x, fits, w2), k4) : E -> R}
  -k2 = {x => Result.bind(&2, &2, exec.Stop, E, E, exec.Exec.must(x, known, w1), k3) : E -> R}
  -k1 = {x => Result.bind(&2, &2, exec.Stop, E, E, exec.Exec.get(x, addr), k2) : E -> R}
  RW.bind(exec.Exec.pay(e, exec.WORK_INST()), k1, L, RW.pay(e, exec.WORK_INST(), L, h),
    +x1 => h1 => RW.bind(exec.Exec.get(x1, addr), k2, L, RW.get(x1, addr, L, h1),
    +x2 => h2 => RW.bind(exec.Exec.must(x2, known, w1), k3, L, RW.must(x2, known, w1, L, h2),
    +x3 => h3 => RW.bind(exec.Exec.must(x3, fits, w2), k4, L, RW.must(x3, fits, w2, L, h3),
    +x4 => h4 => RW.bind(exec.Exec.must(x4, exec.Exec.inst.free(at), w3), k5, L, RW.must(x4, exec.Exec.inst.free(at), w3, L, h4),
    +x5 => h5 => RW.after(exec.Exec.run(x5, fun, argm, then), then, L, RW.run(x5, fun, argm, then, L, h5)))))))

def RW.inst_of(+e: exec.Exec, parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -L: Nat, h: W(e, L)) -> RW(exec.Exec.inst.of(e, parts), L):
  match parts:
    case Fail{s}:
      Unit{}
    case Done{+main <> +init <> +salt <> +argm <> Nil{}}:
      RW.inst_go(e, nanobend.Val.numb(main), nanobend.Val.numb(init), nanobend.Val.numb(salt), argm, L, h)
    case Done{Nil{}}:
      Unit{}
    case Done{a <> Nil{}}:
      Unit{}
    case Done{a <> b <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> d <> q <> rest}:
      Unit{}

def RW.inst(+e: exec.Exec, v: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.inst(e, v), L):
  RW.inst_of(e, exec.Val.parts(3n, v), L, h)

def RW.send_put(+e: exec.Exec, +self: hash.Hash, left: Maybe<&2, state.Entry>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.put(e, self, left), L):
  match left:
    case None{}:
      Unit{}
    case Some{+left}:
      RW.put(e, self, left, L, h)

def RW.take_go(+e: exec.Exec, +coin: word.U64, wait: List<&2, exec.Call>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.take.go(e, coin, wait), L):
  match wait:
    case exec.Call{+self, from, n, q, stat} <> Nil{}:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      +at = state.State.get(exec.Exec.tree(e), self)
      -k = {x => exec.Exec.send.put(x, self, exec.Exec.send.from(at, coin)) : exec.Exec -> R}
      RW.bind(exec.Exec.get(e, self), k, L, RW.get(e, self, L, h),
        +x => hx => RW.send_put(x, self, exec.Exec.send.from(at, coin), L, hx))
    case exec.Call{+self, +from, +n, +have, +stat} <> +c2 <> +rest:
      +left = word.U64.sub(have, coin)
      +w = {exec.Call{self, from, n, left, stat} <> c2 <> rest : List<&2, exec.Call>}
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      Pick.both(R, word.U64.is_lt(have, coin), Fail{exec.Why{"Send: not enough coin"}}, Done{exec.Exec.wait(e, w)},
        r => RW(r, L), Unit{}, W.wait(e, w, L, h))
    case Nil{}:
      Unit{}

def RW.send_take(e: exec.Exec, +coin: word.U64, -L: Nat, h: W(e, L)) -> RW(exec.Exec.send.take(e, coin), L):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      RW.take_go(e, coin, wait, L, h)

def RW.send_in(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +into: exec.Call, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.in(e, addr, coin, argm, into), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {x => Done{exec.Exec.send.into(x, coin, argm, into)} : exec.Exec -> R}
  RW.bind(exec.Exec.take(e, addr), k, L, RW.take(e, addr, L, h), +x => hx => W.send_into(x, coin, argm, into, L, hx))

def RW.answer_after(r: Result<&2, &2, exec.Stop, exec.Exec>, -L: Nat, hr: RW(r, L)) ->
  RW(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, r, x => Done{exec.Exec.answer(x, Nil{})}), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {x => Done{exec.Exec.answer(x, Nil{})} : exec.Exec -> R}
  RW.bind(r, k, L, hr, +x => hx => W.answer(x, Nil{}, L, hx))

def RW.send_give(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, to: Maybe<&2, state.Entry>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.give(e, addr, coin, argm, to), L):
  match to:
    case None{}:
      +u = {state.User{addr, coin} : state.Entry}
      RW.answer_after(exec.Exec.put(e, addr, u), L, RW.put(e, addr, u, L, h))
    case Some{state.User{+key, +have}}:
      +u = {state.User{key, word.U64.add(have, coin)} : state.Entry}
      RW.answer_after(exec.Exec.put(e, addr, u), L, RW.put(e, addr, u, L, h))
    case Some{state.Cont{+have, +n, +stat}}:
      +into = {exec.Call{addr, exec.Exec.self(e), n, word.U64.add(have, coin), stat} : exec.Call}
      RW.send_in(e, addr, coin, argm, into, L, h)
    case Some{state.Busy{}}:
      Unit{}

def RW.send_to(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.to(e, addr, coin, argm), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +to = state.State.get(exec.Exec.tree(e), addr)
  -k = {x => exec.Exec.send.give(x, addr, coin, argm, to) : exec.Exec -> R}
  RW.bind(exec.Exec.get(e, addr), k, L, RW.get(e, addr, L, h), +x => hx => RW.send_give(x, addr, coin, argm, to, L, hx))

def RW.send_then(+x: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, -L: Nat, hx: W(x, L)) ->
  RW(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm)), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {y => exec.Exec.send.to(y, addr, coin, argm) : exec.Exec -> R}
  RW.bind(exec.Exec.send.take(x, coin), k, L, RW.send_take(x, coin, L, hx), +y => hy => RW.send_to(y, addr, coin, argm, L, hy))

def RW.send_go(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.send.go(e, addr, coin, argm), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k2 = {y => exec.Exec.send.to(y, addr, coin, argm) : exec.Exec -> R}
  -k = {x => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), k2) : exec.Exec -> R}
  RW.bind(exec.Exec.pay(e, exec.WORK_SEND()), k, L, RW.pay(e, exec.WORK_SEND(), L, h),
    +x => hx => RW.send_then(x, addr, coin, argm, L, hx))

def RW.send_of(+e: exec.Exec, parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -L: Nat, h: W(e, L)) -> RW(exec.Exec.send.of(e, parts), L):
  match parts:
    case Fail{s}:
      Unit{}
    case Done{+addr <> +coin <> +argm <> Nil{}}:
      +a = vm.Val.hash(addr)
      +c = nanobend.Val.numb(coin)
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -k = {u => exec.Exec.send.go(e, a, c, argm) : Unit -> R}
      RW.near_val(exec.Val.near(addr), k, L, RW.send_go(e, a, c, argm, L, h))
    case Done{Nil{}}:
      Unit{}
    case Done{a <> Nil{}}:
      Unit{}
    case Done{a <> b <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> q <> rest}:
      Unit{}

def RW.send(+e: exec.Exec, v: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.send(e, v), L):
  RW.send_of(e, exec.Val.parts(2n, v), L, h)

def RW.hash_near(+e: exec.Exec, data: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.hash.near(e, data), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +numbs = exec.Data.numbs(data)
  +many = List.length(&2, word.U64, numbs)
  +hh = hash.Hash.of(exec.Data.bytes(numbs, bytes.BNil{}))
  -k = {x => Done{exec.Exec.answer(x, exec.Hash.numbs(hh))} : exec.Exec -> R}
  RW.bind(exec.Exec.pay.many(e, exec.WORK_HASH(), many), k, L, RW.pay_many(e, exec.WORK_HASH(), many, L, h),
    +x => hx => W.answer(x, exec.Hash.numbs(hh), L, hx))

def RW.hash(+e: exec.Exec, +data: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.hash(e, data), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {u => exec.Exec.hash.near(e, data) : Unit -> R}
  RW.near_val(exec.Val.near(data), k, L, RW.hash_near(e, data, L, h))

def RW.defn_end(+e: exec.Exec, +many: Nat, kept: Result<&2, &2, String, vm.Vm>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.defn.end(e, many, kept), L):
  match kept:
    case Fail{why}:
      Unit{}
    case Done{+book}:
      +was = exec.Exec.book(e)
      +more = vm.Defn.cells(many, was, vm.Vm.book(book))
      +from = word.U64.from_u32(nanobend.Book.size(was))
      W.answer(exec.Exec.defn.put(e, book, more), [from], L, W.defn_put(e, book, more, L, h))

def RW.defn_go(e: exec.Exec, +numbs: List<&2, word.U64>, +many: Nat, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.defn.go(e, numbs, many), L):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      +text = exec.Bytes.text(exec.Data.bytes(numbs, bytes.BNil{}))
      RW.defn_end(e, many, vm.Vm.keep(book, text), L, h)

def RW.defn_then(+x: exec.Exec, +each: Nat, +numbs: List<&2, word.U64>, +many: Nat, -L: Nat, hx: W(x, L)) ->
  RW(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many)), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {y => exec.Exec.defn.go(y, numbs, many) : exec.Exec -> R}
  RW.bind(exec.Exec.pay.many(x, each, many), k, L, RW.pay_many(x, each, many, L, hx), +y => hy => RW.defn_go(y, numbs, many, L, hy))

def RW.defn_near(+e: exec.Exec, code: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.defn.near(e, code), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +numbs = exec.Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  +each = Nat.mul(8n, nanobend.REACH_BYTE())
  -k2 = {y => exec.Exec.defn.go(y, numbs, many) : exec.Exec -> R}
  -k = {x => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay.many(x, each, many), k2) : exec.Exec -> R}
  RW.bind(exec.Exec.pay(e, nanobend.REACH_WORK()), k, L, RW.pay(e, nanobend.REACH_WORK(), L, h),
    +x => hx => RW.defn_then(x, each, numbs, many, L, hx))

def RW.defn(+e: exec.Exec, +code: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.defn(e, code), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k = {u => exec.Exec.defn.near(e, code) : Unit -> R}
  RW.near_val(exec.Val.near(code), k, L, RW.defn_near(e, code, L, h))

def RW.actn(a: nanobend.Val, +e: exec.Exec, +way: Nat, -L: Nat, h: W(e, L)) -> RW(exec.Exec.actn(a, e, way), L):
  match a way:
    case nanobend.VInj{c, False{}, +v} 0n:
      RW.defn(e, v, L, h)
    case nanobend.VInj{c, False{}, +v} 1n:
      RW.inst(e, v, L, h)
    case nanobend.VInj{c, False{}, +v} 2n:
      RW.send(e, v, L, h)
    case nanobend.VInj{c, True{}, +v} 2n:
      RW.hash(e, v, L, h)
    case nanobend.VInj{c, True{}, +v} 0n:
      RW.actn(v, e, 1n, L, h)
    case nanobend.VInj{c, True{}, +v} 1n:
      RW.actn(v, e, 2n, L, h)
    case nanobend.VInj{c, True{}, +v} 1n+1n+1n+p:
      RW.actn(v, e, 1n+way, L, h)
    case nanobend.VInj{c, False{}, v} 1n+1n+1n+p:
      Unit{}
    case nanobend.VOne{} way:
      Unit{}
    case nanobend.VNum{n} way:
      Unit{}
    case nanobend.VTup{c, x, y} way:
      Unit{}
    case nanobend.VRow{n, bits, v} way:
      Unit{}
    case nanobend.VFar{at, t} way:
      Unit{}

def RW.done_k(+x: exec.Exec, +ws: List<&2, exec.Call>, +retr: nanobend.Val, -L: Nat, hx: W(x, L)) ->
  RW(exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, ws), retr), exec.ThenCall{}), L):
  +w = exec.Exec.wait(x, ws)
  RW.call(exec.Exec.give(w, retr), exec.ThenCall{}, L, W.give(w, retr, L, W.wait(x, ws, L, hx)))

def RW.done_go(+e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val, wait: List<&2, exec.Call>, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.done.go(e, stat, retr, wait), L):
  match wait:
    case exec.Call{+self, from, +n, +coin, q} <> +c <> +rest:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      +ws = {c <> rest : List<&2, exec.Call>}
      +cont = {state.Cont{coin, n, stat} : state.Entry}
      -k = {x => exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, ws), retr), exec.ThenCall{}) : exec.Exec -> R}
      RW.bind(exec.Exec.put(e, self, cont), k, L, RW.put(e, self, cont, L, h),
        +x => hx => RW.done_k(x, ws, retr, L, hx))
    case exec.Call{self, from, n, coin, q} <> Nil{}:
      W.wait(e, Nil{}, L, h)
    case Nil{}:
      W.wait(e, Nil{}, L, h)

def RW.done(e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.done(e, stat, retr), L):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      RW.done_go(e, stat, retr, wait, L, h)

def RW.step_exec(+e: exec.Exec, +a: nanobend.Val, +stat: nanobend.Val, -L: Nat, h: W(e, L)) ->
  RW(exec.Exec.step.exec(e, a, stat), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +kept = exec.Exec.keep(e, stat)
  -k = {x => exec.Exec.call(x, exec.ThenCall{}) : exec.Exec -> R}
  RW.bind(exec.Exec.actn(a, kept, 0n), k, L, RW.actn(a, kept, 0n, L, W.keep(e, stat, L, h)),
    +x => hx => RW.call(x, exec.ThenCall{}, L, hx))

def RW.step_go(+e: exec.Exec, io: nanobend.Val, -L: Nat, h: W(e, L)) -> RW(exec.Exec.step.go(e, io), L):
  match io:
    case nanobend.VInj{c, True{}, nanobend.VTup{d, +a, +stat}}:
      RW.step_exec(e, a, stat, L, h)
    case nanobend.VInj{c, False{}, nanobend.VTup{d, +stat, +retr}}:
      RW.done(e, stat, retr, L, h)
    case nanobend.VInj{c, x, nanobend.VOne{}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VNum{n}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VInj{q1, q2, q3}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VRow{q1, q2, q3}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VFar{q1, q2}}:
      Unit{}
    case nanobend.VFar{q1, q2}:
      Unit{}
    case nanobend.VOne{}:
      Unit{}
    case nanobend.VNum{n}:
      Unit{}
    case nanobend.VTup{q1, q2, q3}:
      Unit{}
    case nanobend.VRow{q1, q2, q3}:
      Unit{}

def RW.step(e: exec.Exec, -L: Nat, h: W(e, L)) -> RW(exec.Exec.step(e), L):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      RW.step_go(e, gave, L, h)

def RW.loop_next(
  r: Result<&2, &2, exec.Stop, exec.Exec>,
  -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  -left: Nat,
  -L: Nat,
  hr: RW(r, L),
  hk: @e: exec.Exec -> W(e, L) -> RW(rest(e), L)
) -> RW(exec.Exec.loop.next(r, rest, left), L):
  match r:
    case Fail{exec.Why{why}}:
      Unit{}
    case Fail{exec.Want{at, key}}:
      Unit{}
    case Fail{exec.Lack{at, lt}}:
      Unit{}
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Unit{}
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{exec.Exec{book, root, high, heat, code, Nil{}, main, gave, sent}}:
      hr
    case Done{exec.Exec{+book, +root, +high, +heat, +code, +w <> +ws, +main, +gave, +sent}}:
      hk(exec.Exec{book, root, high, heat, code, w <> ws, main, gave, sent})(hr)

def RW.loop_go(
  r: Result<&2, &2, exec.Stop, exec.Exec>,
  -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  -from: exec.Exec,
  -left: Nat,
  -L: Nat,
  hr: RW(r, L),
  hk: @e: exec.Exec -> W(e, L) -> RW(rest(e), L)
) -> RW(exec.Exec.loop.go(r, rest, from, left), L):
  match r:
    case Fail{exec.Why{why}}:
      Unit{}
    case Fail{exec.Want{at, key}}:
      Unit{}
    case Fail{exec.Lack{at, lt}}:
      Unit{}
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Unit{}
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{x}:
      RW.loop_next(Done{x}, rest, left, L, hr, hk)

def RW.loop(turns: Nat, +e: exec.Exec, -L: Nat, h: W(e, L)) -> RW(exec.Exec.loop(turns, e), L):
  match turns:
    case 0n:
      Unit{}
    case 1n+t:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -k = {x => exec.Exec.loop(t, x) : exec.Exec -> R}
      RW.loop_go(exec.Exec.step(e), k, e, t, L, RW.step(e, L, h), x => hx => RW.loop(t, x, L, hx))

def RW.first(
  r: Result<&2, &2, exec.Stop, exec.Exec>,
  -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  -turns: Nat,
  -L: Nat,
  hr: RW(r, L),
  hk: @e: exec.Exec -> W(e, L) -> RW(rest(e), L)
) -> RW(exec.Exec.first(r, rest, turns), L):
  match r:
    case Fail{exec.Why{why}}:
      Unit{}
    case Fail{exec.Want{at, key}}:
      Unit{}
    case Fail{exec.Lack{at, lt}}:
      Unit{}
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Unit{}
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{x}:
      hk(x)(hr)

# What a Tx's body leaves: at most L work, if it began with at most L.
def RW.tx_run(+e: exec.Exec, +owed: Nat, +turns: Nat, -L: Nat, h: W(e, L)) -> RW(exec.Tx.apply.run(e, owed, turns), L):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -k2 = {y => exec.Exec.loop(turns, y) : exec.Exec -> R}
  -k = {x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), k2, turns) : exec.Exec -> R}
  RW.bind(exec.Exec.pay(e, owed), k, L, RW.pay(e, owed, L, h),
    +x => hx => RW.first(exec.Exec.call(x, exec.ThenFirst{}), k2, turns, L, RW.call(x, exec.ThenFirst{}, L, hx),
      y => hy => RW.loop(turns, y, L, hy)))

# A failed body
# -------------

# Of a Bool.if whose second arm fails: if it is Done, its first arm is.
def If.done_take(
  c: Bool,
  -a: Unit -> Result<&2, &2, exec.Stop, exec.Land>,
  -w: exec.Stop,
  -land: exec.Land
) -> (
  {
    word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, c, a, u => Fail{w})
    == Done{land}
    : Result<&2, &2, exec.Stop, exec.Land>
  } ->
  {a(Unit{}) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>}
):
  match c:
    case True{}:
      e => e
    case False{}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      e => Empty.absurd({a(Unit{}) == Done{land} : R}, Result.clash(&2, &2, exec.Stop, exec.Land, w, land, e))

# Of a Bool.if, what holds of each arm, knowing the Bool, holds of it.
def If.both_eq(
  -A: Type,
  c: Bool,
  -a: Unit -> A,
  -b: Unit -> A,
  -P: A -> Type,
  x: {c == True{} : Bool} -> P(a(Unit{})),
  y: {c == False{} : Bool} -> P(b(Unit{}))
) -> P(word.Bool.if(A, c, a, b)):
  match c:
    case True{}:
      x({==})
    case False{}:
      y({==})

# What Nat.is_le says, as laws.Nat.le.
def Nat.is_le.le(a: Nat, b: Nat) -> (
  {Nat.is_le(a, b) == True{} : Bool} -> laws.Nat.le(a, b)
):
  match a b:
    case 0n b:
      e => Nat.le.zero(b)
    case 1n+p 0n:
      e => Empty.absurd(laws.Nat.le(1n+p, 0n), Bool.clash(e))
    case 1n+p 1n+q:
      e => Nat.le.after(p, q, Nat.is_le.le(p, q)(e))

# A number less another, at most r: the number is at most the other and r.
def Nat.sub.add_le(e: Nat, f: Nat, +r: Nat) -> (
  laws.Nat.le(Nat.sub(e, f), r) -> laws.Nat.le(e, Nat.add(f, r))
):
  match e f:
    case 0n f:
      h => Nat.le.zero(Nat.add(f, r))
    case 1n+p 0n:
      h => h
    case 1n+p 1n+q:
      h => Nat.le.after(p, Nat.add(q, r), Nat.sub.add_le(p, q, r)(h))

# The Land in a Done, or d.
def Res.land(r: Result<&2, &2, exec.Stop, exec.Land>, d: exec.Land) -> exec.Land:
  match r:
    case Fail{w}:
      d
    case Done{x}:
      x

# What P says of the Land in a Done; nothing of a Fail.
def All.land(r: Result<&2, &2, exec.Stop, exec.Land>, P: exec.Land -> Type) -> Type:
  match r:
    case Fail{w}:
      Unit
    case Done{x}:
      P(x)

# What tx_failed says of a Land l, a Tx's after its fee left the state
# whose keep is g: its body failed (a why), and l is the Book as it was,
# past g's cells, and g's state (laws.Grown.land); or its body ran (no why),
# the file's end that it left at most n cells past the Book's, and its work
# left at most k.
type Fails<-b: vm.Vm, -n: Nat, -k: Nat, -g: state.Grown, -l: exec.Land> is Type:
  Failed{
    why: String,
    same: {l == laws.Grown.land(b, why, g) : exec.Land}
  }
  Ran{
    next: vm.Vm,
    root: state.Tree,
    end: Nat,
    left: Nat,
    same: {l == exec.Land{vm.Vm.fill.put(next, end), root, "", left} : exec.Land},
    fits: laws.Nat.le(end, Nat.add(vm.Vm.fill(b), n)),
    bound: laws.Nat.le(left, k)
  }

# Fails, as a def.
def Fails.is(-b: vm.Vm, -n: Nat, -k: Nat, -g: state.Grown, -l: exec.Land) -> Type:
  Fails<b, n, k, g, l>

def Fails.kept(-book: vm.Vm, -n: Nat, -k: Nat, w: String, g: state.Grown) ->
  Fails.is(book, n, k, g, exec.Tx.apply.kept(book, w, g)):
  match g:
    case state.Grown{tree, end}:
      Failed{w, {==}}

def Fails.fail(
  +book: vm.Vm, -n: Nat, -k: Nat, +root: state.Tree, +from: hash.Hash, +user: state.Entry, w: String
) -> (
  -g: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  Fails.is(book, n, k, g, exec.Tx.apply.fail(book, root, from, user, w))
):
  Fails.kept(book, n, k, w, state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book)))

def Fails.sized(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +next: vm.Vm,
  +room: Nat,
  +code: Nat,
  +work: Nat,
  g: state.Grown,
  -K: Nat,
  hb: laws.Nat.le(work, K)
) -> (
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  Fails.is(book, room, K, G, exec.Tx.apply.sized(book, root, from, user, next, room, code, work, g))
):
  match g:
    case state.Grown{tree, +end}:
      -G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
      +wrote = Nat.sub(end, vm.Vm.fill(book))
      fits = Nat.is_le(code, room) && Nat.is_le(wrote, Nat.sub(room, code))
      -l = {exec.Land{vm.Vm.fill.put(next, end), tree, "", work} : exec.Land}
      -kept = {u => l : Unit -> exec.Land}
      -out = {u => exec.Tx.apply.fail(book, root, from, user, "out of size") : Unit -> exec.Land}
      +f = vm.Vm.fill(book)
      -P = {x => Fails.is(book, room, K, G, x) : exec.Land -> Type}
      If.both_eq(
        exec.Land,
        fits,
        kept,
        out,
        P,
        e => Bool.and_both(Nat.is_le(code, room), Nat.is_le(wrote, Nat.sub(room, code)), P(l), e,
          p => q =>
            le1 = Nat.is_le.le(Nat.sub(end, f), Nat.sub(room, code))(q)
            le2 = Nat.le.trans(Nat.sub(end, f), Nat.sub(room, code), room, le1, Nat.sub.le(room, code))
            Ran{next, tree, end, work, {==}, Nat.sub.add_le(end, f, room)(le2), hb}
        ),
        e => Fails.fail(book, room, K, root, from, user, "out of size")
      )

def Fails.end(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +room: Nat,
  r: Result<&2, &2, exec.Stop, exec.Exec>,
  -K: Nat,
  hr: RW(r, K)
) -> (
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  All.land(exec.Tx.apply.end(book, root, from, user, room, r), x => Fails.is(book, room, K, G, x))
):
  match r:
    case Fail{exec.Why{why}}:
      Fails.fail(book, room, K, root, from, user, why)
    case Fail{exec.Want{at, key}}:
      Fails.fail(book, room, K, root, from, user, "a read met the file outside a step")
    case Fail{exec.Lack{at, lt}}:
      Fails.fail(book, room, K, root, from, user, "a read met the file outside a step")
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Fails.fail(book, room, K, root, from, user, "a read met the file outside a step")
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{exec.Exec{+next, +tree, high, heat, code, wait, fun, gave, sent}}:
      g = state.Tree.kept(tree, vm.Vm.fill(next))
      work = nanobend.Heat.left(heat)
      Fails.sized(book, root, from, user, next, room, code, work, g, K, hr)

def Fails.reached(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +paid: state.Tree,
  +owed: Nat,
  +born: Nat,
  +seen: nanobend.Seen,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  body: nanobend.Body
) -> (
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  -p: exec.Paid = exec.Paid{root, from, user, paid, owed, born, seen}
  All.land(exec.Tx.apply.reached(book, p, high, work, room, body), x => Fails.is(book, room, work, G, x))
):
  match body:
    case nanobend.Body{b, None{}}:
      Fails.fail(book, room, work, root, from, user, "body: its last definition is not a main")
    case nanobend.Body{+b, Some{+last}}:
      -G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
      next = vm.Vm.body(book, b)
      left = work
      main = exec.Tx.apply.main(b, vm.Def.main(b, last))
      +zero = word.U64.zero()
      stat = nanobend.Val.sign(nanobend.VOne{}, False{})
      wait = {[exec.Call{from, from, zero, zero, stat}] : List<&2, exec.Call>}
      +turns = Nat.add(2n, Nat.div(work, exec.WORK_CALL()))
      fun = nanobend.Def.fun(last)
      none = vm.Data.val([], 0n)
      heat = nanobend.Heat.hand(nanobend.Heat.new(left, seen), born)
      +e = {exec.Exec{next, paid, high, heat, 0n, wait, fun, none, zero} : exec.Exec}
      +r = exec.Tx.apply.run(e, owed, turns)
      -R = Result<&2, &2, exec.Stop, exec.Land>
      -a = {u => exec.Tx.apply.end(book, root, from, user, room, r) : Unit -> R}
      -no = {u => Done{exec.Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")} : Unit -> R}
      Bool.if_both(
        R,
        main,
        a,
        no,
        x => All.land(x, y => Fails.is(book, room, work, G, y)),
        Fails.end(book, root, from, user, room, r, work, RW.tx_run(e, owed, turns, work, Nat.le.refl(work))),
        Fails.fail(book, room, work, root, from, user, "body: its last definition is not a main")
      )

def Fails.body(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +paid: state.Tree,
  +owed: Nat,
  +born: Nat,
  +seen: nanobend.Seen,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  load: Result<&2, &2, String, nanobend.Body>
) -> (
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  -p: exec.Paid = exec.Paid{root, from, user, paid, owed, born, seen}
  All.land(exec.Tx.apply.body(book, p, high, work, room, load), x => Fails.is(book, room, work, G, x))
):
  match load:
    case Fail{why}:
      Fails.fail(book, room, work, root, from, user, "body: " ++ why)
    case Done{nanobend.Body{+b, +last}}:
      Fails.reached(book, root, from, user, paid, owed, born, seen, high, work, room, nanobend.Body{b, last})

def Fails.put(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +paid: state.Tree,
  +nodes: Nat,
  +born: Nat,
  toll: nanobend.Toll,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  +load: Result<&2, &2, String, nanobend.Body>
) -> (
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  -p: exec.Paid = exec.Tx.apply.put(root, from, user, paid, nodes, born, toll)
  All.land(exec.Tx.apply.body(book, p, high, work, room, load), x => Fails.is(book, room, work, G, x))
):
  match toll:
    case nanobend.Toll{w, seen}:
      Fails.body(book, root, from, user, paid, Nat.add(w, nodes), born, seen, high, work, room, load)

def Fails.paid(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  -asked: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +link: word.Vec(hash.Hash, 32n),
  +name: hash.Hash,
  +high: word.U64,
  +coin: word.U64,
  +work: Nat,
  +room: Nat,
  +seen: nanobend.Seen
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, asked, size, salt, body, sign.Sign{link}, name}
  -user: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  All.land(exec.Tx.apply.paid(book, root, t, high, coin, work, room, seen), x => Fails.is(book, room, work, G, x))
):
  +user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
  paid = state.State.set(root, from, user)
  nodes = exec.Walk.work(state.State.set.met(root, from), state.State.set.hashed(root, from))
  born = state.State.set.cells(root, from, user)
  toll = nanobend.Seen.reads(state.State.set.reads(root, from), seen, 0n)
  load = nanobend.Book.body(vm.Vm.book(book), exec.Bytes.text(body))
  Fails.put(book, root, from, user, paid, nodes, born, toll, high, work, room, load)

# Fails with a bound k1 on the work left holds with any k2 at least k1.
def Fails.weaken(-b: vm.Vm, -n: Nat, -k1: Nat, +k2: Nat, -g: state.Grown, -l: exec.Land, f: Fails<b, n, k1, g, l>, le: laws.Nat.le(k1, k2)) ->
  Fails<b, n, k2, g, l>:
  match f:
    case Failed{w, same}:
      Failed{w, same}
    case Ran{next, root, end, left, same, fits, bound}:
      Ran{next, root, end, left, same, fits, Nat.le.trans(left, k1, k2, bound, le)}

# A Tx.apply.go of the user `key` that is Done{land}: land Fails.
def Fails.go(
  +net: tx.Net,
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  +work: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +link: word.Vec(hash.Hash, 32n),
  +name: hash.Hash,
  +high: word.U64,
  +key: hash.Hash,
  +coin: word.U64,
  +nodes: Nat,
  toll: nanobend.Toll,
  +land: exec.Land
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name}
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  -who: Maybe<&2, state.Entry> = Some{state.User{key, coin}}
  -go: R = exec.Tx.apply.go(net, book, root, t, high, who, nodes, toll)
  -user: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -G: state.Grown = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
  -room: Nat = exec.Tx.room(size, word.U64.from_nat(tx.Tx.bytes(t)))
  {go == Done{land} : R} -> Fails.is(book, room, word.U64.size(work), G, land)
):
  match toll:
    case nanobend.Toll{owed, +seen}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      -L = exec.Land
      +t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = exec.Tx.room(size, bytes)
      +w = word.U64.size(work)
      +o = Nat.add(owed, exec.Walk.work(nodes, 1n))
      +least = Nat.is_lt(w, exec.LEAST_WORK()) || Nat.is_lt(room, exec.LEAST_ROOM())
      +unpaid = Nat.is_lt(w, o)
      +left = Nat.sub(w, o)
      +c = tx.Tx.signed(net, t, key)
      +x = exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen)
      -done = {u => x : Unit -> R}
      -w3 = {exec.Why{"the signature is not of the account's key"} : exec.Stop}
      -sig = {u => word.Bool.if(R, c, done, u => Fail{w3}) : Unit -> R}
      -w2 = {exec.Why{"the work or the size is under a Tx's least"} : exec.Stop}
      -fit = {u => word.Bool.if(R, least, u => Fail{w2}, sig) : Unit -> R}
      -w1 = {exec.Why{Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")} : exec.Stop}
      +first = unpaid || word.U64.is_lt(coin, fees)
      -user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
      -G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
      e =>
        d = If.done_take(c, done, w3, land)(
          If.fail_left(least, w2, sig, land)(If.fail_left(first, w1, fit, land)(e))
        )
        f = Equal.move(R, r => All.land(r, l => Fails.is(book, room, left, G, l)), x, Done{land}, d,
          Fails.paid(book, root, from, next, fees, work, size, salt, body, link, name, high, coin, left, room, seen)
        )
        Fails.weaken(book, room, left, w, G, land, f, Nat.sub.le(w, o))

# Why a Tx's body failed.
def Land.why(l: exec.Land) -> String:
  match l:
    case exec.Land{book, root, why, left}:
      why

def Fails.why_of(-b: vm.Vm, -w: String, g: state.Grown) ->
  {Land.why(laws.Grown.land(b, w, g)) == w : String}:
  match g:
    case state.Grown{tree, end}:
      {==}

# A Land that is laws.Grown.land(book, w, g) and whose why is `why`: w is why.
def Fails.same_why(
  -book: vm.Vm,
  +g: state.Grown,
  -left: vm.Vm,
  -after: state.Tree,
  -why: String,
  -rest: Nat,
  -w: String,
  +same: {exec.Land{left, after, why, rest} == laws.Grown.land(book, w, g) : exec.Land}
) -> {exec.Land{left, after, why, rest} == laws.Grown.land(book, why, g) : exec.Land}:
  -L = exec.Land
  -l = {exec.Land{left, after, why, rest} : L}
  -m = laws.Grown.land(book, w, g)
  q = Equal.trans(
    String, why, Land.why(m), w,
    Equal.cong(L, String, x => Land.why(x), l, m, same),
    Fails.why_of(book, w, g)
  )
  Equal.move(String, x => {l == laws.Grown.land(book, x, g) : L}, w, why, Equal.sym(String, why, w, q), same)

# What Fails says of a Land whose why is not empty: tx_failed's words.
def Fails.said(
  -book: vm.Vm,
  -n: Nat,
  -k: Nat,
  +g: state.Grown,
  -left: vm.Vm,
  -after: state.Tree,
  -why: String,
  -rest: Nat,
  f: Fails<book, n, k, g, exec.Land{left, after, why, rest}>
) -> (
  -l: exec.Land = exec.Land{left, after, why, rest}
  {String.is_empty(why) == False{} : Bool} -> {l == laws.Grown.land(book, why, g) : exec.Land}
):
  match f:
    case Failed{w, same}:
      e => Fails.same_why(book, g, left, after, why, rest, w, same)
    case Ran{bk, rt, end, lf, same, fits, bound}:
      -L = exec.Land
      -l = {exec.Land{left, after, why, rest} : L}
      -G = {l == laws.Grown.land(book, why, g) : L}
      e =>
        q = Equal.cong(L, String, x => Land.why(x), l, exec.Land{vm.Vm.fill.put(bk, end), rt, "", lf}, same)
        r = Equal.cong(String, Bool, x => String.is_empty(x), why, "", q)
        Empty.absurd(G, Bool.clash(Equal.trans(Bool, False{}, String.is_empty(why), True{}, Equal.sym(Bool, String.is_empty(why), False{}, e), r)))

# The Book that a Tx left.
def Land.book(l: exec.Land) -> vm.Vm:
  match l:
    case exec.Land{book, root, why, left}:
      book

def Vm.fill_put(v: vm.Vm, -e: Nat) -> {vm.Vm.fill(vm.Vm.fill.put(v, e)) == e : Nat}:
  match v:
    case vm.Vm{book, files, fill}:
      {==}

# What Fails says of any Land: chain_pays' words.
def Fails.pays(
  -book: vm.Vm,
  -n: Nat,
  -k: Nat,
  +g: state.Grown,
  -left: vm.Vm,
  -after: state.Tree,
  -why: String,
  -rest: Nat,
  f: Fails<book, n, k, g, exec.Land{left, after, why, rest}>
) -> (
  -l: exec.Land = exec.Land{left, after, why, rest}
  Or(laws.Nat.le(vm.Vm.fill(left), Nat.add(vm.Vm.fill(book), n)), {l == laws.Grown.land(book, why, g) : exec.Land})
):
  match f:
    case Failed{w, same}:
      Inr{Fails.same_why(book, g, left, after, why, rest, w, same)}
    case Ran{nx, rt, +end, lf, same, fits, bound}:
      -L = exec.Land
      -l = {exec.Land{left, after, why, rest} : L}
      -put = vm.Vm.fill.put(nx, end)
      a = Equal.cong(L, vm.Vm, x => Land.book(x), l, exec.Land{put, rt, "", lf}, same)
      b = Equal.cong(vm.Vm, Nat, x => vm.Vm.fill(x), left, put, a)
      c = Equal.trans(Nat, vm.Vm.fill(left), vm.Vm.fill(put), end, b, Vm.fill_put(nx, end))
      -B = Nat.add(vm.Vm.fill(book), n)
      Inl{Equal.move(Nat, x => laws.Nat.le(x, B), end, vm.Vm.fill(left), Equal.sym(Nat, vm.Vm.fill(left), end, c), fits)}

def laws.tx_failed(
  net,
  book,
  root,
  from,
  next,
  fees,
  work,
  size,
  salt,
  body,
  link,
  name,
  high,
  key,
  coin,
  left,
  after,
  why,
  rest
):
  -R = Result<&2, &2, exec.Stop, exec.Land>
  +s = {sign.Sign{link} : sign.Sign}
  +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
  +land = {exec.Land{left, after, why, rest} : exec.Land}
  nodes = state.State.get.met(root, from)
  reads = state.State.get.reads(root, from)
  toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
  payer => lands =>
    f = Fails.go(
      net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land
    )((
      %payer : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
      At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(lands)
    ))
    user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
    G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
    -bytes = word.U64.from_nat(tx.Tx.bytes(t))
    -room = exec.Tx.room(size, bytes)
    Fails.said(book, room, word.U64.size(work), G, left, after, why, rest, f)

def laws.chain_pays(
  net,
  book,
  root,
  from,
  next,
  fees,
  work,
  size,
  salt,
  body,
  link,
  name,
  high,
  key,
  coin,
  left,
  after,
  why,
  rest
):
  -R = Result<&2, &2, exec.Stop, exec.Land>
  +s = {sign.Sign{link} : sign.Sign}
  +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
  +land = {exec.Land{left, after, why, rest} : exec.Land}
  nodes = state.State.get.met(root, from)
  reads = state.State.get.reads(root, from)
  toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
  payer => lands =>
    f = Fails.go(
      net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land
    )((
      %payer : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
      At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(lands)
    ))
    user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
    G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
    -bytes = word.U64.from_nat(tx.Tx.bytes(t))
    -room = exec.Tx.room(size, bytes)
    Fails.pays(book, room, word.U64.size(work), G, left, after, why, rest, f)

# The work that a Tx left.
def Land.rest(l: exec.Land) -> Nat:
  match l:
    case exec.Land{book, root, why, left}:
      left

def Grown.rest0(-b: vm.Vm, -w: String, g: state.Grown) -> {Land.rest(laws.Grown.land(b, w, g)) == 0n : Nat}:
  match g:
    case state.Grown{tree, end}:
      {==}

# What Fails says of the work a Tx left: at most k.
def Fails.rest(
  -book: vm.Vm, -n: Nat, +k: Nat, +g: state.Grown, -left: vm.Vm, -after: state.Tree, -why: String, -rest: Nat,
  f: Fails<book, n, k, g, exec.Land{left, after, why, rest}>
) -> laws.Nat.le(rest, k):
  match f:
    case Failed{w, same}:
      -L = exec.Land
      -l = {exec.Land{left, after, why, rest} : L}
      -m = laws.Grown.land(book, w, g)
      q = Equal.trans(Nat, rest, Land.rest(m), 0n, Equal.cong(L, Nat, x => Land.rest(x), l, m, same), Grown.rest0(book, w, g))
      Equal.move(Nat, x => laws.Nat.le(x, k), 0n, rest, Equal.sym(Nat, rest, 0n, q), Nat.le.zero(k))
    case Ran{nx, rt, end, lf, same, fits, bound}:
      -L = exec.Land
      -l = {exec.Land{left, after, why, rest} : L}
      q = Equal.cong(L, Nat, x => Land.rest(x), l, exec.Land{vm.Vm.fill.put(nx, end), rt, "", lf}, same)
      Equal.move(Nat, x => laws.Nat.le(x, k), lf, rest, Equal.sym(Nat, rest, lf, q), bound)

# tx_bound for each entry the sender can have: an account's Tx Fails within its
# work; a Tx of any other sender does not land.
def Bound.entry(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +next: hash.Hash, +fees: word.U64, +work: word.U64,
  +size: word.U64, +salt: word.U64, +body: bytes.Bytes, +link: word.Vec(hash.Hash, 32n), +name: hash.Hash,
  +high: word.U64, +left: vm.Vm, +after: state.Tree, +why: String, +rest: Nat, e: Maybe<&2, state.Entry>
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name}
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -nodes: Nat = state.State.get.met(root, from)
  -toll: nanobend.Toll = nanobend.Seen.reads(state.State.get.reads(root, from), nanobend.Seen.none(), 0n)
  {exec.Tx.apply.go(net, book, root, t, high, e, nodes, toll) == Done{land} : R} -> laws.Nat.le(rest, word.U64.size(work))
):
  match e:
    case Some{state.User{+key, +coin}}:
      +t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
      +land = {exec.Land{left, after, why, rest} : exec.Land}
      +nodes = state.State.get.met(root, from)
      +toll = nanobend.Seen.reads(state.State.get.reads(root, from), nanobend.Seen.none(), 0n)
      user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
      G = state.Tree.kept(state.State.set(root, from, user), vm.Vm.fill(book))
      -room = exec.Tx.room(size, word.U64.from_nat(tx.Tx.bytes(t)))
      lands =>
        f = Fails.go(net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land)(lands)
        Fails.rest(book, room, word.U64.size(work), G, left, after, why, rest, f)
    case None{}:
      -G = laws.Nat.le(rest, word.U64.size(work))
      lands => Empty.absurd(G, Result.clash(&2, &2, exec.Stop, exec.Land, exec.Why{"the account cannot pay the fee"}, exec.Land{left, after, why, rest}, lands))
    case Some{state.Cont{c, m, v}}:
      -G = laws.Nat.le(rest, word.U64.size(work))
      lands => Empty.absurd(G, Result.clash(&2, &2, exec.Stop, exec.Land, exec.Why{"the account cannot pay the fee"}, exec.Land{left, after, why, rest}, lands))
    case Some{state.Busy{}}:
      -G = laws.Nat.le(rest, word.U64.size(work))
      lands => Empty.absurd(G, Result.clash(&2, &2, exec.Stop, exec.Land, exec.Why{"the account cannot pay the fee"}, exec.Land{left, after, why, rest}, lands))

def laws.tx_bound(net, book, root, from, next, fees, work, size, salt, body, link, name, high, left, after, why, rest):
  +e = state.State.get(root, from)
  -t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
  +key = state.Hash.key(from)
  -land = {exec.Land{left, after, why, rest} : exec.Land}
  lands => Bound.entry(net, book, root, from, next, fees, work, size, salt, body, link, name, high, left, after, why, rest, e)(
    At.go(net, book, root, t, high, from, key, state.Tree.wants(root, key), land)(lands)
  )


# What holds of True if b is True, and of False if b is False, holds of
# b.
def Bool.case(
  b: Bool,
  -P: Bool -> Type,
  yes: {True{} == b : Bool} -> P(True{}),
  no: {False{} == b : Bool} -> P(False{})
) -> P(b):
  match b:
    case True{}:
      yes({==})
    case False{}:
      no({==})

# A word compares equal to itself.
def Word.cmp.self(n: Nat, w: Word(n)) -> {EQ{} == Word.cmp(n, w, w) : Cmp}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match w:
        case WCon{True{}, t}:
          %Word.cmp.self(p, t) : {
            EQ{} == Word.cmp.fin(True{}, True{}, _) : Cmp
          }
          {==}
        case WCon{False{}, t}:
          %Word.cmp.self(p, t) : {
            EQ{} == Word.cmp.fin(False{}, False{}, _) : Cmp
          }
          {==}

# U64
# ---

# The first bit of a word, and its bits after it.
def Word.first(-n: Nat, w: Word(1n+n)) -> Bool:
  match w:
    case WCon{b, t}:
      b

def Word.rest(-n: Nat, w: Word(1n+n)) -> Word(n):
  match w:
    case WCon{b, t}:
      t

# No bit is set in a word and in a word of zeros.
def Word.and.zero(n: Nat, w: Word(n)) -> {
  Word.zero(n) == Word.and(n, w, Word.zero(n)) : Word(n)
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match w:
        case WCon{True{}, t}:
          %Word.and.zero(p, t) : {
            Word.zero(1n+p) == WCon{False{}, _} : Word(1n+p)
          }
          {==}
        case WCon{False{}, t}:
          %Word.and.zero(p, t) : {
            Word.zero(1n+p) == WCon{False{}, _} : Word(1n+p)
          }
          {==}

# Two words that are one with a zero bit put at their ends are one.
def Word.pad.same(
  n: Nat,
  a: Word(n),
  b: Word(n),
  +e: {Word.shr.pad(n, a) == Word.shr.pad(n, b) : Word(1n+n)}
) -> {a == b : Word(n)}:
  match n:
    case 0n:
      match a b:
        case WNil{} WNil{}:
          {==}
    case 1n+p:
      match a b:
        case WCon{x, s} WCon{y, t}:
          -W = Word(2n+p)
          -V = Word(1n+p)
          -u = Word.shr.pad(1n+p, WCon{x, s})
          -v = Word.shr.pad(1n+p, WCon{y, t})
          f = Equal.cong(W, Bool, w => Word.first(1n+p, w), u, v, e)
          g = Equal.cong(W, V, w => Word.rest(1n+p, w), u, v, e)
          %f : {WCon{x, s} == WCon{_, t} : V}
          %Word.pad.same(p, s, t, g) : {WCon{x, s} == WCon{x, _} : V}
          {==}

# U32
# ---

# The 32 bits of a number.
def U32.word(a: U32) -> Word(32n):
  match a:
    case U32{w}:
      w

# A number is odd when its first bit is set.
def U32.odd.is(b: Bool, t: Word(31n)) -> {
  b == word.U32.is_odd(U32{WCon{b, t}}) : Bool
}:
  match b:
    case True{}:
      %Word.and.zero(31n, t) : {
        True{}
        == Cmp.is_eq(
          Word.cmp.fin(True{}, True{}, Word.cmp(31n, _, Word.zero(31n)))
        )
        : Bool
      }
      {==}
    case False{}:
      %Word.and.zero(31n, t) : {
        False{}
        == Cmp.is_eq(
          Word.cmp.fin(False{}, True{}, Word.cmp(31n, _, Word.zero(31n)))
        )
        : Bool
      }
      {==}

# Two numbers that are both odd, or both not, and one after a shift, are
# one.
def U32.shr.same(
  i: U32,
  j: U32,
  o: {word.U32.is_odd(i) == word.U32.is_odd(j) : Bool},
  e: {(i >> 1n : U32) == (j >> 1n : U32) : U32}
) -> {i == j : U32}:
  match i j:
    case U32{WCon{b, +s}} U32{WCon{c, +t}}:
      -B = Bool
      -W = Word(32n)
      -x = {U32{WCon{b, s}} : U32}
      -y = {U32{WCon{c, t}} : U32}
      -u = {U32{Word.shr.pad(31n, s)} : U32}
      -v = {U32{Word.shr.pad(31n, t)} : U32}
      f = Equal.trans(
        B,
        b,
        word.U32.is_odd(x),
        c,
        U32.odd.is(b, s),
        Equal.trans(
          B,
          word.U32.is_odd(x),
          word.U32.is_odd(y),
          c,
          o,
          Equal.sym(B, c, word.U32.is_odd(y), U32.odd.is(c, t))
        )
      )
      g = Word.pad.same(
        31n, s, t, Equal.cong(U32, W, a => U32.word(a), u, v, e)
      )
      %f : {U32{WCon{b, s}} == U32{WCon{_, t}} : U32}
      %g : {U32{WCon{b, s}} == U32{WCon{b, _}} : U32}
      {==}

# What a turn says of its number: 0, that it is zero; 1, that it is not
# odd; more, that it is.
def U32.turn.says(i: U32, k: Nat) -> Data:
  match k:
    case 0n:
      {True{} == U32.is_zero(i) : Bool}
    case 1n:
      {False{} == word.U32.is_odd(i) : Bool}
    case 2n+q:
      {True{} == word.U32.is_odd(i) : Bool}

def U32.turn.is(+i: U32, -k: Nat, e: {k == word.U32.turn(i) : Nat}) ->
  U32.turn.says(i, k):
  -odd = word.U32.is_odd(i)
  %Equal.sym(Nat, k, word.U32.turn(i), e) : U32.turn.says(i, _)
  Bool.case(
    U32.is_zero(i),
    z => U32.turn.says(
      i, Bool.pick(Nat, z, 0n, Bool.pick(Nat, odd, 2n, 1n))
    ),
    f => f,
    f => Bool.case(
      word.U32.is_odd(i),
      o => U32.turn.says(i, Bool.pick(Nat, o, 2n, 1n)),
      g => g,
      g => g
    )
  )

# Two numbers whose turns are 0 are one.
def U32.turn.end(
  +i: U32,
  +j: U32,
  ei: {0n == word.U32.turn(i) : Nat},
  ej: {0n == word.U32.turn(j) : Nat}
) -> {i == j : U32}:
  -B = Bool
  f = Equal.sym(B, True{}, U32.is_zero(i), U32.turn.is(i, 0n, ei))
  g = Equal.sym(B, True{}, U32.is_zero(j), U32.turn.is(j, 0n, ej))
  Equal.trans(
    U32,
    i,
    0,
    j,
    U32.eq_same(i, 0)(f),
    Equal.sym(U32, j, 0, U32.eq_same(j, 0)(g))
  )

# Two numbers whose turns are 1, and that are one after a shift, are
# one.
def U32.turn.low(
  +i: U32,
  +j: U32,
  ei: {1n == word.U32.turn(i) : Nat},
  ej: {1n == word.U32.turn(j) : Nat},
  e: {(i >> 1n : U32) == (j >> 1n : U32) : U32}
) -> {i == j : U32}:
  -B = Bool
  -x = word.U32.is_odd(i)
  -y = word.U32.is_odd(j)
  f = Equal.sym(B, False{}, x, U32.turn.is(i, 1n, ei))
  U32.shr.same(
    i, j, Equal.trans(B, x, False{}, y, f, U32.turn.is(j, 1n, ej)), e
  )

# And so are two whose turns are over 1.
def U32.turn.high(
  +i: U32,
  +j: U32,
  -q: Nat,
  -r: Nat,
  ei: {2n+q == word.U32.turn(i) : Nat},
  ej: {2n+r == word.U32.turn(j) : Nat},
  e: {(i >> 1n : U32) == (j >> 1n : U32) : U32}
) -> {i == j : U32}:
  -B = Bool
  -x = word.U32.is_odd(i)
  -y = word.U32.is_odd(j)
  f = Equal.sym(B, True{}, x, U32.turn.is(i, 2n+q, ei))
  U32.shr.same(
    i, j, Equal.trans(B, x, True{}, y, f, U32.turn.is(j, 2n+r, ej)), e
  )

# Tab
# ---

# What Tab.get gives of i with n bits of it left: the entry that the walk
# finds (word.Tab.find.go), or `d`.
def Tab.get.go(-A: Data, n: Nat, t: word.Tab<A>, i: U32, d: A, k: Nat) -> A:
  Maybe.default(&2, A, word.Tab.find.go(A, n, t, i, k), d)

# Nothing is got under a Tip.
def Tab.get.tip(-A: Data, n: Nat, -j: U32, -d: A, -k: Nat) -> {
  Tab.get.go(A, n, word.Tip{}, j, d, k) == d : A
}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      {==}

# A set at i leaves what is got at another number, j: n bits of each are
# left to read, and ki and kj are their turns.
def Tab.set.other.go(
  -A: Data,
  +n: Nat,
  t: word.Tab<A>,
  +i: U32,
  +j: U32,
  -x: A,
  -d: A,
  ki: Nat,
  kj: Nat,
  ei: {ki == word.U32.turn(i) : Nat},
  ej: {kj == word.U32.turn(j) : Nat},
  ne: {i == j : U32} -> Empty
) -> {
  Tab.get.go(A, n, word.Tab.set.go(A, n, t, i, x, ki), j, d, kj)
  == Tab.get.go(A, n, t, j, d, kj)
  : A
}:
  match n t ki kj:
    case 0n t ki kj:
      {==}
    case 1n+p word.Tip{} 0n 0n:
      Empty.absurd({x == d : A}, ne(U32.turn.end(i, j, ei, ej)))
    case 1n+p word.Tip{} 0n 1n:
      +b = (j >> 1n : U32)
      Tab.get.tip(A, p, b, d, word.U32.turn(b))
    case 1n+p word.Tip{} 0n 2n+r:
      +b = (j >> 1n : U32)
      Tab.get.tip(A, p, b, d, word.U32.turn(b))
    case 1n+p word.Tip{} 1n 0n:
      {==}
    case 1n+p word.Tip{} 1n 1n:
      +a = (i >> 1n : U32)
      +b = (j >> 1n : U32)
      -T = word.Tab<A>
      -s = word.Tab.set.go(A, p, {word.Tip{} : T}, a, x, word.U32.turn(a))
      Equal.trans(
        A,
        Tab.get.go(A, p, s, b, d, word.U32.turn(b)),
        Tab.get.go(A, p, {word.Tip{} : T}, b, d, word.U32.turn(b)),
        d,
        Tab.set.other.go(
          A,
          p,
          word.Tip{},
          a,
          b,
          x,
          d,
          word.U32.turn(a),
          word.U32.turn(b),
          {==},
          {==},
          e => ne(U32.turn.low(i, j, ei, ej, e))
        ),
        Tab.get.tip(A, p, b, d, word.U32.turn(b))
      )
    case 1n+p word.Tip{} 1n 2n+r:
      +b = (j >> 1n : U32)
      Tab.get.tip(A, p, b, d, word.U32.turn(b))
    case 1n+p word.Tip{} 2n+q 0n:
      {==}
    case 1n+p word.Tip{} 2n+q 1n:
      +b = (j >> 1n : U32)
      Tab.get.tip(A, p, b, d, word.U32.turn(b))
    case 1n+p word.Tip{} 2n+q 2n+r:
      +a = (i >> 1n : U32)
      +b = (j >> 1n : U32)
      -T = word.Tab<A>
      -s = word.Tab.set.go(A, p, {word.Tip{} : T}, a, x, word.U32.turn(a))
      Equal.trans(
        A,
        Tab.get.go(A, p, s, b, d, word.U32.turn(b)),
        Tab.get.go(A, p, {word.Tip{} : T}, b, d, word.U32.turn(b)),
        d,
        Tab.set.other.go(
          A,
          p,
          word.Tip{},
          a,
          b,
          x,
          d,
          word.U32.turn(a),
          word.U32.turn(b),
          {==},
          {==},
          e => ne(U32.turn.high(i, j, q, r, ei, ej, e))
        ),
        Tab.get.tip(A, p, b, d, word.U32.turn(b))
      )
    case 1n+p word.Bin{at, lo, hi} 0n 0n:
      -G = {
        Maybe.default(&2, A, Some{x}, d) == Maybe.default(&2, A, at, d) : A
      }
      Empty.absurd(G, ne(U32.turn.end(i, j, ei, ej)))
    case 1n+p word.Bin{at, lo, hi} 0n 1n:
      {==}
    case 1n+p word.Bin{at, lo, hi} 0n 2n+r:
      {==}
    case 1n+p word.Bin{at, lo, hi} 1n 0n:
      {==}
    case 1n+p word.Bin{at, lo, hi} 1n 1n:
      +a = (i >> 1n : U32)
      +b = (j >> 1n : U32)
      Tab.set.other.go(
        A,
        p,
        lo,
        a,
        b,
        x,
        d,
        word.U32.turn(a),
        word.U32.turn(b),
        {==},
        {==},
        e => ne(U32.turn.low(i, j, ei, ej, e))
      )
    case 1n+p word.Bin{at, lo, hi} 1n 2n+r:
      {==}
    case 1n+p word.Bin{at, lo, hi} 2n+q 0n:
      {==}
    case 1n+p word.Bin{at, lo, hi} 2n+q 1n:
      {==}
    case 1n+p word.Bin{at, lo, hi} 2n+q 2n+r:
      +a = (i >> 1n : U32)
      +b = (j >> 1n : U32)
      Tab.set.other.go(
        A,
        p,
        hi,
        a,
        b,
        x,
        d,
        word.U32.turn(a),
        word.U32.turn(b),
        {==},
        {==},
        e => ne(U32.turn.high(i, j, q, r, ei, ej, e))
      )

# A set at i leaves what is got at another number.
def Tab.set.other(
  -A: Data,
  t: word.Tab<A>,
  +i: U32,
  +j: U32,
  -x: A,
  -d: A,
  ne: {i == j : U32} -> Empty
) -> {
  word.Tab.get(A, d, word.Tab.set(A, t, i, x), j) == word.Tab.get(A, d, t, j)
  : A
}:
  Tab.set.other.go(
    A,
    33n,
    t,
    i,
    j,
    x,
    d,
    word.U32.turn(i),
    word.U32.turn(j),
    {==},
    {==},
    ne
  )

# The order of U32
# ----------------

# A number equals itself.
def U32.eq_self(x: U32) -> {True{} == U32.is_eq(x, x) : Bool}:
  match x:
    case U32{w}:
      %Word.cmp.self(32n, w) : {True{} == Cmp.is_eq(_) : Bool}
      {==}

def Pool() -> Data:
  List<&2, node.Pend>

# A node after its block being built took a unit: the Txs `txs`, of the
# account `from`, up to the one named `last`.
def Node.landed(
  +n: node.Node,
  from: hash.Hash,
  last: hash.Hash,
  book: vm.Vm,
  root: state.Tree,
  txs: List<&2, node.Pend>,
  why: String
) -> node.Node:
  +d = node.Node.get.draft(n)
  pool = node.Pool.land(
    node.Node.get.pool(n), from, last, node.Draft.txns(d), True{}
  )
  pool = node.Pool.fall(pool)
  c = chain.Chain.built(node.Node.get.chain(n), book, root)
  n = node.Node.set.draft(node.Node.set.chain(n, c), node.Draft.adds(txs, d))
  node.Node.set.why(node.Node.set.pool(n, pool), why)

def Nat.pos(n: Nat) -> Type:
  match n:
    case 0n:
      Empty
    case 1n+p:
      Unit

# No number and one is none.
def Nat.succ.clash(-a: Nat, e: {1n+a == 0n : Nat}) -> Empty:
  %e : Nat.pos(_)
  Unit{}

# The path of the number i ends within m steps and one: i, shifted right
# m times, is 0.
def Key.fits(m: Nat, i: U32) -> Data:
  match m:
    case 0n:
      {True{} == U32.is_zero(i) : Bool}
    case 1n+p:
      Key.fits(p, (i >> 1n : U32))

# A number that is 0 has no turn but the end.
def U32.zero.turn(
  +i: U32,
  -q: Nat,
  z: {True{} == U32.is_zero(i) : Bool},
  ek: {1n+q == word.U32.turn(i) : Nat}
) -> Empty:
  -B = Bool
  Nat.succ.clash(
    q,
    (
      %U32.eq_same(i, 0)(Equal.sym(B, True{}, U32.is_zero(i), z)) : {
        1n+q == word.U32.turn(_) : Nat
      }
      ek
    )
  )

# Every number's path ends within 33 steps: it has 32 bits.
def U32.fits(i: U32) -> Key.fits(32n, i):
  match i:
    case U32{
      WCon{b0, WCon{b1, WCon{b2, WCon{b3, WCon{b4, WCon{b5, WCon{b6, WCon{b7,
      WCon{b8, WCon{b9, WCon{b10, WCon{b11, WCon{b12, WCon{b13, WCon{b14,
      WCon{b15, WCon{b16, WCon{b17, WCon{b18, WCon{b19, WCon{b20, WCon{b21,
      WCon{b22, WCon{b23, WCon{b24, WCon{b25, WCon{b26, WCon{b27, WCon{b28,
      WCon{b29, WCon{b30, WCon{b31, WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}
    }:
      {==}

# What is set at a number is got at it, if its path ends within the
# steps that are left, m and one.
def Tab.set.same.go(
  -A: Data,
  +m: Nat,
  t: word.Tab<A>,
  +i: U32,
  -x: A,
  -d: A,
  k: Nat,
  ek: {k == word.U32.turn(i) : Nat},
  fits: Key.fits(m, i)
) -> {
  Tab.get.go(A, 1n+m, word.Tab.set.go(A, 1n+m, t, i, x, k), i, d, k)
  == x
  : A
}:
  match m t k:
    case m word.Tip{} 0n:
      {==}
    case m word.Bin{at, lo, hi} 0n:
      {==}
    case 0n t 1n+q:
      -G = {
        Tab.get.go(
          A, 1n, word.Tab.set.go(A, 1n, t, i, x, 1n+q), i, d, 1n+q
        )
        == x
        : A
      }
      Empty.absurd(G, U32.zero.turn(i, q, fits, ek))
    case 1n+p word.Tip{} 1n:
      +j = (i >> 1n : U32)
      Tab.set.same.go(
        A, p, word.Tip{}, j, x, d, word.U32.turn(j), {==}, fits
      )
    case 1n+p word.Tip{} 2n+q:
      +j = (i >> 1n : U32)
      Tab.set.same.go(
        A, p, word.Tip{}, j, x, d, word.U32.turn(j), {==}, fits
      )
    case 1n+p word.Bin{at, lo, hi} 1n:
      +j = (i >> 1n : U32)
      Tab.set.same.go(
        A, p, lo, j, x, d, word.U32.turn(j), {==}, fits
      )
    case 1n+p word.Bin{at, lo, hi} 2n+q:
      +j = (i >> 1n : U32)
      Tab.set.same.go(
        A, p, hi, j, x, d, word.U32.turn(j), {==}, fits
      )

def Tab.set.same(-A: Data, t: word.Tab<A>, +i: U32, -x: A, -d: A) -> {
  word.Tab.get(A, d, word.Tab.set(A, t, i, x), i) == x : A
}:
  Tab.set.same.go(A, 32n, t, i, x, d, word.U32.turn(i), {==}, U32.fits(i))

# The end's copy
# --------------

# Two numbers that U32.is_eq does not take for one are two.
def U32.ne.of(
  +a: U32, +t: U32, f: {False{} == U32.is_eq(a, t) : Bool}
) -> ({a == t : U32} -> Empty):
  -B = Bool
  eq => Bool.differ(
    Equal.trans(
      B,
      True{},
      U32.is_eq(a, t),
      False{},
      (
        %eq : {True{} == U32.is_eq(a, _) : B}
        U32.eq_self(a)
      ),
      Equal.sym(B, False{}, U32.is_eq(a, t), f)
    )
  )

# Where the block of a place lies in the file.
def Chain.ends(c: chain.Chain, e: word.U64) -> Data:
  {chain.Chain.end(c) == e : word.U64}

def Chain.fst_ends(-B: Data, p: chain.Chain & B, e: word.U64) -> Data:
  match p:
    case (c, b):
      Chain.ends(c, e)

# Chain.apply.put leaves the file's end, whatever the state kept.
def Chain.apply.put_ends(
  c: chain.Chain,
  -place: U32,
  -h: U32,
  -l: chain.Link,
  k: chain.Kept,
  -n: chain.Near,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.apply.put(c, place, h, l, k, n), e):
  match c k:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      end
    } chain.Kept{r, v, kout}:
      hc

def Chain.apply.end_ends(
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  d: chain.After,
  +from: Nat,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.apply.end(c, place, l, b, d, from), e):
  match d:
    case chain.After{+book, +root, +fees, +spent, +whys}:
      +mine = chain.Block.mine(b)
      +high = chain.Link.high(l)
      +more = word.U64.add(block.Block.reward(high), fees)
      +to = chain.Entry.gain(state.State.get(root, mine), mine, more)
      +g = state.Tree.kept(state.State.set(root, mine, to), vm.Vm.fill(book))
      +k = chain.Kept.made(book, g, from)
      +many = Nat.add(1n, List.length(&2, tx.Tx, chain.Block.txns(b)))
      +each = word.U64.mul(
        word.U64.from_nat(520n), word.U64.from_nat(chain.HOLD_WORK())
      )
      +path = word.U64.mul(word.U64.from_nat(many), each)
      +done = chain.Link.done(l, k, word.U64.add(spent, path))
      -n = {
        chain.Near{place, b, List.reverse(&2, String, whys)} : chain.Near
      }
      Chain.apply.put_ends(c, place, word.U64.lo(high), done, k, n, e, hc)

def Chain.apply.near_ends(
  c: chain.Chain,
  -h: U32,
  -n: chain.Near,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.apply.near(c, h, n), e):
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      end
    }:
      hc

def Chain.apply.paid_ends(
  want: Maybe<&2, Nat>,
  -key: hash.Hash,
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  d: chain.After,
  +from: Nat,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.fst_ends(chain.Applied, chain.Chain.apply.paid(want, key, c, place, l, b, d, from), e):
  match want:
    case Some{at}:
      hc
    case None{}:
      Chain.apply.end_ends(c, place, l, b, d, from, e, hc)

def Chain.apply.go_ends(
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  d: Result<&2, &2, exec.Stop, chain.After>,
  +from: Nat,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.fst_ends(chain.Applied, chain.Chain.apply.go(c, place, l, b, d, from), e):
  match d:
    case Fail{exec.Why{why}}:
      -n = {chain.Near{place, b, Nil{}} : chain.Near}
      Chain.apply.near_ends(c, chain.Link.height(l), n, e, hc)
    case Fail{exec.Want{at, key}}:
      hc
    case Fail{exec.Lack{at, t}}:
      hc
    case Fail{exec.Stall{at, t, ran, x, then}}:
      hc
    case Fail{exec.Hold{at, w, turns}}:
      hc
    case Fail{exec.Wants{at, k}}:
      hc
    case Done{chain.After{+book, +root, fees, spent, whys}}:
      +key = state.Hash.key(chain.Block.mine(b))
      want = state.Tree.wants(root, key)
      d = {chain.After{book, root, fees, spent, whys} : chain.After}
      Chain.apply.paid_ends(want, key, c, place, l, b, d, from, e, hc)

def Chain.apply_ends(
  +net: tx.Net,
  c: chain.Chain,
  +place: U32,
  +b: block.Block,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.fst_ends(chain.Applied, chain.Chain.apply(net, c, place, b), e):
  match c:
    case chain.Chain{
      +links, +size, +index, +line, +best, +at, +ahead, +root, +book, +origin,
      +near, +end
    }:
      +c0 = {
        chain.Chain{
          links, size, index, line, best, at, ahead, root, book, origin, near,
          end
        } : chain.Chain
      }
      +l0 = chain.Chain.link(c0, place)
      +parent = chain.Chain.link(c0, chain.Link.prev(l0))
      +l = chain.Link.hold(l0, chain.Link.since(parent))
      +spent = chain.Link.spent(parent)
      +fill = vm.Vm.fill(book)
      -A = chain.After
      +d = {chain.After{book, root, word.U64.zero(), spent, Nil{}} : A}
      +txns = chain.Block.txns(b)
      +high = chain.Link.high(l)
      Chain.apply.go_ends(
        c0,
        place,
        l,
        b,
        chain.Txns.apply(txns, net, high, d),
        fill,
        e,
        hc
      )

def Chain.bad_ends(
  c: chain.Chain, -place: U32, -e: word.U64, hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.bad(c, place), e):
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      end
    }:
      hc

def Chain.back.end_ends(
  c: chain.Chain,
  -links: word.Tab<chain.Link>,
  -to: U32,
  kept: chain.Kept,
  -e: word.U64,
  hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.back.end(c, links, to, kept), e):
  match c kept:
    case chain.Chain{
      was, size, index, line, best, at, ahead, old, vm, origin, near, end
    } chain.Kept{root, book, kout}:
      hc

def Chain.back_ends(
  c: chain.Chain, +to: U32, -e: word.U64, hc: Chain.ends(c, e)
) -> Chain.ends(chain.Chain.back(c, to), e):
  match c:
    case chain.Chain{
      +links, +size, +index, +line, +best, +at, +ahead, +root, +book, +origin,
      +near, +end
    }:
      +c0 = {
        chain.Chain{
          links, size, index, line, best, at, ahead, root, book, origin, near,
          end
        } : chain.Chain
      }
      -from = chain.Chain.count(c0, to)
      -k = U32.to_nat((chain.Chain.count(c0, at) - from : U32))
      +had = chain.Link.kept(chain.Chain.link(c0, to))
      +kept = chain.Chain.back.kept(had, origin)
      -links1 = chain.Chain.back.go(k, links, line, from)
      Chain.back.end_ends(c0, links1, to, kept, e, hc)

def Chain.back.if_ends(
  moved: Bool, +c: chain.Chain, +to: U32, -e: word.U64, hc: Chain.ends(c, e)
) -> Chain.ends(
  word.Bool.if(chain.Chain, moved, u => chain.Chain.back(c, to), u => c), e
):
  match moved:
    case True{}:
      Chain.back_ends(c, to, e, hc)
    case False{}:
      hc

# The file of a chain with the map m (Chain.filed) that ends at e.
#
# A node whose chain has the file f (Laws.file: the file's end).
# Each step of Node.fill keeps it so: the family `_files`, beside the
# `_right`, `_lands`, `_counted` and `_unmarked` ones of the same steps.
def Node.files(n: node.Node, f: word.U64) -> Data:
  -F = word.U64
  {laws.Laws.file(node.Node.get.chain(n)) == f : F}

def Chain.built_files(c: chain.Chain, -book: vm.Vm, -root: state.Tree) -> {
  laws.Laws.file(chain.Chain.built(c, book, root)) == laws.Laws.file(c)
  : word.U64
}:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, old, held, origin, near,
      end
    }:
      {==}

def Chain.ends_fst(-B: Data, p: chain.Chain & B, -e: word.U64) -> (
  Chain.fst_ends(B, p, e) ->
  Chain.ends(Pair.fst(chain.Chain, B, p), e)
):
  match p:
    case (c, b):
      h => h

def Node.chain_files(n: node.Node, -c: chain.Chain) -> {
  laws.Laws.file(node.Node.get.chain(node.Node.set.chain(n, c)))
  == laws.Laws.file(c)
  : word.U64
}:
  match n:
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _}:
      {==}

def Node.pool_files(
  n: node.Node, -pool: Pool(), -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.set.pool(n, pool), f)
):
  match n:
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _}:
      was => was

def Node.wait_files(
  n: node.Node, -w: exec.Stop, -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.wait(n, w), f)
):
  match n:
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, node.Todo{a, d}}:
      was => was

def Node.draft_files(
  n: node.Node, -d: node.Draft, -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.set.draft(n, d), f)
):
  match n:
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _}:
      was => was

def Node.why_files(
  n: node.Node, -why: String, -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.set.why(n, why), f)
):
  match n:
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _}:
      was => was

# A unit that landed: the state and the book that it left are kept by
# Chain.built, which leaves the file.
def Node.landed_files(
  n: node.Node,
  -from: hash.Hash,
  -last: hash.Hash,
  -book: vm.Vm,
  -root: state.Tree,
  -txs: List<&2, node.Pend>,
  -why: String,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(Node.landed(n, from, last, book, root, txs, why), f)
):
  match n:
    case node.Node{c, _, _, _, _, _, _, _, _, _, _, _}:
      -F = word.U64
      -built = chain.Chain.built(c, book, root)
      was => Equal.trans(
        F,
        laws.Laws.file(built),
        laws.Laws.file(c),
        f,
        Chain.built_files(c, book, root),
        was
      )

def Node.took_files(
  +n: node.Node,
  u: node.Bid,
  +lost: word.U128,
  -rest: node.Node -> word.U128 -> node.Node,
  +txs: List<&2, node.Pend>,
  land: Result<&2, &2, node.Halt, exec.Land>,
  -f: word.U64,
  h:
    @m: node.Node ->
    @l: word.U128 ->
    Node.files(m, f) ->
    Node.files(rest(m)(l), f)
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.pack.took(n, u, lost, rest, txs, land), f)
):
  match u land:
    case u Fail{node.Hold{s}}:
      was => Node.wait_files(n, s, f)(was)
    case node.Bid{from, last, fees, work, room, +many, out, late} Fail{node.Drop{+name}}:
      +bit = Bool.pick(U32, many, 1, 2)
      +pool = node.Pool.late(node.Node.get.pool(n), name, bit)
      more = word.U128.add(lost, node.Pool.share(work, room))
      was => h(node.Node.set.pool(n, pool))(
        Bool.pick(word.U128, many, more, lost)
      )(Node.pool_files(n, pool, f)(was))
    case node.Bid{+from, +last, _, _, _, _, _, _} Done{exec.Land{b, r, y, _}}:
      was => h(Node.landed(n, from, last, b, r, txs, y))(lost)(
        Node.landed_files(n, from, last, b, r, txs, y, f)(was)
      )

def Node.best_files(
  +n: node.Node,
  +lost: word.U128,
  -rest: node.Node -> word.U128 -> node.Node,
  best: Maybe<&2, node.Bid>,
  -f: word.U64,
  h:
    @m: node.Node ->
    @l: word.U128 ->
    Node.files(m, f) ->
    Node.files(rest(m)(l), f)
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.pack.put(n, lost, rest, best), f)
):
  match best:
    case None{}:
      was => was
    case Some{+u}:
      +c = node.Node.get.chain(n)
      +txs = node.Node.pack.txs(node.Node.get.pool(n), u)
      +home = node.Node.get.home(n)
      +high = node.Node.height(n)
      +first = {
        exec.Land{chain.Chain.book(c), chain.Chain.state(c), "", 0n} : exec.Land
      }
      land = node.Bid.land(txs, home, high, first)
      was => Node.took_files(n, u, lost, rest, txs, land, f, h)(was)

# The pool's build (Node.pack.go), with all the units that it takes.
def Node.pack_files(
  turns: Nat,
  +n: node.Node,
  +lost: word.U128,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.pack.go(turns, n, lost), f)
):
  match turns:
    case 0n:
      was => was
    case 1n+turns:
      +d = node.Node.get.draft(n)
      best = node.Node.pack.best(
        node.Node.get.pool(n),
        Nil{},
        node.Draft.work(d),
        node.Draft.size(d),
        lost,
        None{}
      )
      -rest = {
        m => l => node.Node.pack.go(turns, m, l)
        : node.Node -> word.U128 -> node.Node
      }
      was => Node.best_files(
        n, lost, rest, best, f,
        m => l => q => Node.pack_files(turns, m, l, f)(q)
      )(was)

def Node.mine_files(
  +n: node.Node,
  mine: Maybe<&2, hash.Hash>,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.pack(n, mine), f)
):
  match mine:
    case None{}:
      was => was
    case Some{addr}:
      turns = List.length(&2, node.Pend, node.Node.get.pool(n))
      was => Node.pack_files(
        1n+Nat.mul(3n, turns), n, word.U128.wide(word.U64.zero(), 0n), f
      )(was)

# The job: the block handed to the miners.
def Node.job_go_files(
  n: node.Node,
  mine: Maybe<&2, hash.Hash>,
  stale: Bool,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.job.go(n, mine, stale), f)
):
  match n mine stale:
    case node.Node{_, _, _, _, _, _, node.Draft{b, w, z, x, o}, _, _, _, _,
      _} Some{mine} False{}:
      was => was
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _} Some{mine} True{}:
      was => was
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _} None{} False{}:
      was => was
    case node.Node{_, _, _, _, _, _, _, _, _, _, _, _} None{} True{}:
      was => was

def Node.job_files(+n: node.Node, -f: word.U64) -> (
  Node.files(n, f) ->
  Node.files(node.Node.job(n), f)
):
  Node.job_go_files(
    n, node.Node.get.mine(n), node.Draft.stale(node.Node.get.draft(n)), f
  )

# The block built again, and the job.
def Node.end_files(+n: node.Node, -f: word.U64) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.end(n), f)
):
  +d = node.Draft.none(node.Node.get.draft(n))
  +m = node.Node.set.draft(n, d)
  +p = node.Node.fill.pack(m, node.Node.get.mine(m))
  was => Node.job_files(node.Node.set.why(p, ""), f)(
    Node.why_files(p, "", f)(
      Node.mine_files(m, node.Node.get.mine(m), f)(
        Node.draft_files(n, d, f)(was)
      )
    )
  )

# The Txs of the blocks that left the line, put back in the pool.
def Node.one_files(
  +n: node.Node,
  +at: Nat,
  -next: node.Node -> Nat -> node.Node,
  t: tx.Tx,
  room: Bool,
  key: Maybe<&2, hash.Hash>,
  -f: word.U64,
  h: @m: node.Node -> @a: Nat -> Node.files(m, f) -> Node.files(next(m)(a), f)
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.one(n, at, next, t, room, key), f)
):
  match room key:
    case True{} Some{key}:
      w = {node.Pend{t, key, 0, 0, word.U64.zero()} : node.Pend}
      +pool = node.Pool.put.go(node.Node.get.pool(n), w, at)
      was => h(node.Node.set.pool(n, pool))(1n+at)(
        Node.pool_files(n, pool, f)(was)
      )
    case True{} None{}:
      was => h(n)(at)(was)
    case False{} key:
      was => h(n)(at)(was)

def Node.txns_files(
  txns: List<&2, tx.Tx>,
  +place: U32,
  +i: Nat,
  +n: node.Node,
  +at: Nat,
  -rest: node.Node -> Nat -> node.Node,
  -f: word.U64,
  h: @m: node.Node -> @a: Nat -> Node.files(m, f) -> Node.files(rest(m)(a), f)
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.txns(txns, place, i, n, at, rest), f)
):
  match txns:
    case Nil{}:
      was => h(n)(at)(was)
    case +t <> +txns:
      -N = node.Node
      size = List.length(&2, node.Pend, node.Node.get.pool(n))
      key = tx.Tx.open(node.Node.get.home(n), t)
      -next = {
        m => a => node.Node.fill.txns(txns, place, 1n+i, m, a, rest)
        : N -> Nat -> N
      }
      was => Node.one_files(
        n,
        at,
        next,
        t,
        Nat.is_lt(size, node.POOL_SIZE()),
        key,
        f,
        m => a => q => Node.txns_files(txns, place, 1n+i, m, a, rest, f, h)(q)
      )(was)

def Node.back_files(
  blocks: List<&2, block.Block>,
  +n: node.Node,
  +at: Nat,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.back(blocks, n, at), f)
):
  match blocks:
    case Nil{}:
      was => was
    case b <> +blocks:
      -N = node.Node
      -rest = {m => a => node.Node.fill.back(blocks, m, a) : N -> Nat -> N}
      was => Node.txns_files(
        chain.Block.txns(b),
        0,
        0n,
        n,
        at,
        rest,
        f,
        m => a => q => Node.back_files(blocks, m, a, f)(q)
      )(was)

# The pool asked again.
def Node.kept_files(
  +n: node.Node,
  +w: node.Pend,
  why: Maybe<&2, String>,
  -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.kept(n, w, why), f)
):
  match why:
    case None{}:
      +pool = List.append(&2, node.Pend, node.Node.get.pool(n), [w])
      was => Node.pool_files(n, pool, f)(was)
    case Some{why}:
      was => was

def Node.keep_files(
  pool: Pool(), +n: node.Node, -f: word.U64
) -> (
  Node.files(n, f) ->
  Node.files(node.Node.fill.keep(pool, n), f)
):
  match pool:
    case Nil{}:
      was => was
    case +w <> pool:
      +x = node.Pend.mark(node.Pend.use(w, 0), (node.Pend.late(w) .&. 1 : U32))
      +far = node.Node.far(n, node.Tx.from(node.Pend.tx(x)))
      +why = node.Node.fill.why(far, n, x)
      +m = node.Node.fill.kept(n, x, why)
      was => Node.keep_files(pool, m, f)(Node.kept_files(n, x, why, f)(was))


def Nf.flip(-A: Type, -a: A, -b: A, e: {a == b : A}) -> {b == a : A}:
  %e : {_ == a : A}
  {==}

# The pool asked again and the block built again: the file stays.
def Node.keeps_files(+n: node.Node, -f: word.U64) -> (
  Node.files(n, f) -> Node.files(node.Node.fill.keeps(n), f)
):
  +pool = node.Node.get.pool(n)
  +none = node.Node.set.pool(n, Nil{})
  was => Node.end_files(node.Node.fill.keep(pool, none), f)(
    Node.keep_files(pool, none, f)(Node.pool_files(n, Nil{}, f)(was))
  )

def Laws.file_end(c: chain.Chain) -> {laws.Laws.file(c) == chain.Chain.end(c) : word.U64}:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near, end
    }:
      {==}

# The state after the block it stands after, a block being built gone: the
# file stays.
def Chain.rest_files(+c: chain.Chain) -> {laws.Laws.file(chain.Chain.rest(c)) == laws.Laws.file(c) : word.U64}:
  -F = word.U64
  +r = chain.Chain.rest(c)
  he = Chain.back.if_ends(chain.Chain.ahead(c), c, chain.Chain.at(c), chain.Chain.end(c), {==})
  Equal.trans(
    F, laws.Laws.file(r), chain.Chain.end(r), laws.Laws.file(c),
    Laws.file_end(r),
    Equal.trans(F, chain.Chain.end(r), chain.Chain.end(c), laws.Laws.file(c), he, Nf.flip(F, laws.Laws.file(c), chain.Chain.end(c), Laws.file_end(c)))
  )

def Node.if_files(s: Bool, -a: node.Node, -b: node.Node, -f: word.U64, ha: Node.files(a, f), hb: Node.files(b, f)) ->
  Node.files(word.Bool.if(node.Node, s, u => a, u => b), f):
  match s:
    case True{}:
      ha
    case False{}:
      hb

# Node.fill: if the state stands after the best block, it is put back after it
# (Chain.rest) and the pool follows; else nothing. The file stays either way.
def Node.fill_files(+n: node.Node, +was: U32) -> Node.files(
  node.Node.fill(n, was), laws.Laws.file(node.Node.get.chain(n))
):
  -F = word.U64
  +c = node.Node.get.chain(n)
  +f = laws.Laws.file(c)
  +r = chain.Chain.rest(c)
  +held = node.Node.set.chain(n, r)
  hr = Equal.trans(F, laws.Laws.file(node.Node.get.chain(held)), laws.Laws.file(r), f, Node.chain_files(n, r), Chain.rest_files(c))
  Node.if_files(chain.Chain.stands(c), node.Node.fill.keeps(held), n, f, Node.keeps_files(held, f)(hr), {==})

def laws.node_files(n, was, c, book, root):
  (Chain.built_files(c, book, root), Node.fill_files(n, was))

# Blocks made
# -----------

# A Tx that Tx.apply lands, its sender the account `key`: its signature opens
# to the key (Tx.go_signed, for any Tx).
def Signed.of(
  +net: tx.Net,
  +book: vm.Vm,
  +root: state.Tree,
  t: tx.Tx,
  +high: word.U64,
  +key: hash.Hash,
  +coin: word.U64,
  +land: exec.Land
) -> (
  {state.State.get(root, laws.Laws.from(t)) == Some{state.User{key, coin}} : Maybe<&2, state.Entry>} ->
  {exec.Tx.apply(net, book, root, t, high) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>} ->
  {tx.Tx.signed(net, t, key) == True{} : Bool}
):
  match t:
    case tx.Tx{+from, +next, +fees, +work, +size, +salt, +body, sign.Sign{+link}, +name}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
      nodes = state.State.get.met(root, from)
      reads = state.State.get.reads(root, from)
      toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      payer => lands =>
        Tx.go_signed(
          net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land
        )((
          %payer : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
          At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(lands)
        ))

# A Tx that Tx.apply lands has an account as its sender, whose key its
# signature opens to (Laws.user_signed of its entry e).
def Signed.user(
  +net: tx.Net,
  +book: vm.Vm,
  +root: state.Tree,
  t: tx.Tx,
  +high: word.U64,
  e: Maybe<&2, state.Entry>,
  +land: exec.Land
) -> (
  {state.State.get(root, laws.Laws.from(t)) == e : Maybe<&2, state.Entry>} ->
  {exec.Tx.apply(net, book, root, t, high) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>} ->
  laws.Laws.user_signed(net, t, e)
):
  match t e:
    case t Some{state.User{+key, +coin}}:
      eqe => eql => Signed.of(net, book, root, t, high, key, coin, land)(eqe)(eql)
    case tx.Tx{+from, +next, +fees, +work, +size, +salt, +body, +s, +name} None{}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
      -nodes = state.State.get.met(root, from)
      -reads = state.State.get.reads(root, from)
      -toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      -w = {exec.Why{"the account cannot pay the fee"} : exec.Stop}
      eqe => eql => Result.clash(&2, &2, exec.Stop, exec.Land, w, land, (
        %eqe : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
        At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(eql)
      ))
    case tx.Tx{+from, +next, +fees, +work, +size, +salt, +body, +s, +name} Some{state.Cont{c, m, v}}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
      -nodes = state.State.get.met(root, from)
      -reads = state.State.get.reads(root, from)
      -toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      -w = {exec.Why{"the account cannot pay the fee"} : exec.Stop}
      eqe => eql => Result.clash(&2, &2, exec.Stop, exec.Land, w, land, (
        %eqe : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
        At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(eql)
      ))
    case tx.Tx{+from, +next, +fees, +work, +size, +salt, +body, +s, +name} Some{state.Busy{}}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
      -nodes = state.State.get.met(root, from)
      -reads = state.State.get.reads(root, from)
      -toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      -w = {exec.Why{"the account cannot pay the fee"} : exec.Stop}
      eqe => eql => Result.clash(&2, &2, exec.Stop, exec.Land, w, land, (
        %eqe : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
        At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(eql)
      ))

# What Txns.apply does with one Tx whose Tx.apply gave r, then the Txs after.
def Txns.then(
  txns: List<&2, tx.Tx>,
  +net: tx.Net,
  +high: word.U64,
  +t: tx.Tx,
  d: chain.After,
  r: Result<&2, &2, exec.Stop, exec.Land>
) -> Result<&2, &2, exec.Stop, chain.After>:
  chain.Txns.apply.next(
    chain.Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), r),
    d => chain.Txns.apply(txns, net, high, d)
  )

# One Tx of Signed.all; ih: what Signed.all says of the Txs after it.
def Signed.step(
  txns: List<&2, tx.Tx>,
  +net: tx.Net,
  +high: word.U64,
  +t: tx.Tx,
  +book: vm.Vm,
  +root: state.Tree,
  d: chain.After,
  e: Maybe<&2, state.Entry>,
  +eqe: {state.State.get(root, laws.Laws.from(t)) == e : Maybe<&2, state.Entry>},
  r: Result<&2, &2, exec.Stop, exec.Land>,
  +eqr: {exec.Tx.apply(net, book, root, t, high) == r : Result<&2, &2, exec.Stop, exec.Land>},
  -out: chain.After,
  ih: @x: chain.After ->
    {chain.Txns.apply(txns, net, high, x) == Done{out} : Result<&2, &2, exec.Stop, chain.After>} ->
    laws.Laws.signed(txns, net, high, x)
) -> (
  {Txns.then(txns, net, high, t, d, exec.Tx.apply(net, book, root, t, high)) == Done{out} : Result<&2, &2, exec.Stop, chain.After>} ->
  laws.Laws.signed.go(net, t, d, e, r, x => laws.Laws.signed(txns, net, high, x))
):
  match d r:
    case d Fail{why}:
      h => Unit{}
    case chain.After{+bk, +rt, +sum, +spent, +whys} Done{exec.Land{+b2, +r2, +w2, +l2}}:
      -M = Result<&2, &2, exec.Stop, chain.After>
      +land = {exec.Land{b2, r2, w2, l2} : exec.Land}
      -d = {chain.After{bk, rt, sum, spent, whys} : chain.After}
      h =>
        u = Signed.user(net, book, root, t, high, e, land)(eqe)(eqr)
        +used = word.U64.sub(tx.Tx.work(t), word.U64.from_nat(l2))
        +next = {chain.After{b2, r2, word.U64.add(sum, tx.Tx.fees(t)), word.U64.add(spent, used), w2 <> whys} : chain.After}
        g = Equal.move(
          Result<&2, &2, exec.Stop, exec.Land>,
          x => {Txns.then(txns, net, high, t, d, x) == Done{out} : M},
          exec.Tx.apply(net, book, root, t, high),
          Done{land},
          eqr,
          h
        )
        (u, ih(next)(g))

# The Txs that Txns.apply takes all land signed by their senders' keys.
def Signed.all(
  txns: List<&2, tx.Tx>,
  +net: tx.Net,
  +high: word.U64,
  d: chain.After,
  -out: chain.After
) -> (
  {chain.Txns.apply(txns, net, high, d) == Done{out} : Result<&2, &2, exec.Stop, chain.After>} ->
  laws.Laws.signed(txns, net, high, d)
):
  match txns d:
    case Nil{} d:
      h => Unit{}
    case +t <> +txns chain.After{+book, +root, +sum, +spent, +whys}:
      +d = {chain.After{book, root, sum, spent, whys} : chain.After}
      +r = exec.Tx.apply(net, book, root, t, high)
      +e = state.State.get(root, laws.Laws.from(t))
      h => Signed.step(txns, net, high, t, book, root, d, e, {==}, r, {==}, out, x => q => Signed.all(txns, net, high, x, out)(q))(h)

def Applied.went(a: chain.Applied) -> Bool:
  match a:
    case chain.Went{}:
      True{}
    case _:
      False{}

# Only Went is Went.
def Applied.not_went(a: chain.Applied, n: {Applied.went(a) == False{} : Bool}, e: {a == chain.Went{} : chain.Applied}) -> Empty:
  -A = chain.Applied
  Bool.clash(Equal.trans(Bool, False{}, Applied.went(a), True{}, Equal.sym(Bool, Applied.went(a), False{}, n),
    Equal.cong(A, Bool, x => Applied.went(x), a, chain.Went{}, e)))

# The reward's walk: Went only if it met no far part.
def Made.paid(
  want: Maybe<&2, Nat>,
  +key: hash.Hash,
  +net: tx.Net,
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  +txns: List<&2, tx.Tx>,
  +high: word.U64,
  +d: chain.After,
  +out: chain.After,
  +from: Nat,
  +eq: {chain.Txns.apply(txns, net, high, d) == Done{out} : Result<&2, &2, exec.Stop, chain.After>}
) -> (
  -took = Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.paid(want, key, c, place, l, b, out, from))
  {took == chain.Went{} : chain.Applied} -> laws.Laws.signed(txns, net, high, d)
):
  match want:
    case Some{at}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Want{at, key}}, {==}, e))
    case None{}:
      e => Signed.all(txns, net, high, d, out)(eq)

# Chain.apply.go took the block (Went) only if Txns.apply gave Done.
def Made.go(
  +net: tx.Net,
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  +txns: List<&2, tx.Tx>,
  +high: word.U64,
  +d: chain.After,
  m: Result<&2, &2, exec.Stop, chain.After>,
  +from: Nat,
  +eq: {chain.Txns.apply(txns, net, high, d) == m : Result<&2, &2, exec.Stop, chain.After>}
) -> (
  -took = Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, m, from))
  {took == chain.Went{} : chain.Applied} -> laws.Laws.signed(txns, net, high, d)
):
  match m:
    case Fail{exec.Why{w}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Bad{}, {==}, e))
    case Fail{exec.Want{at, key}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Want{at, key}}, {==}, e))
    case Fail{exec.Lack{at, t}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Lack{at, t}}, {==}, e))
    case Fail{exec.Stall{at, t, ran, x, then}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Stall{at, t, ran, x, then}}, {==}, e))
    case Fail{exec.Hold{at, w, turns}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Hold{at, w, turns}}, {==}, e))
    case Fail{exec.Wants{at, k}}:
      e => Empty.absurd(laws.Laws.signed(txns, net, high, d), Applied.not_went(chain.Waits{exec.Wants{at, k}}, {==}, e))
    case Done{chain.After{+bk, +rt, +fees, +sp, +whys}}:
      +out = {chain.After{bk, rt, fees, sp, whys} : chain.After}
      +key = state.Hash.key(chain.Block.mine(b))
      Made.paid(state.Tree.wants(rt, key), key, net, c, place, l, b, txns, high, d, out, from, eq)

def laws.made_signed(net, c, place, b):
  match c:
    case chain.Chain{
      +links, +size, +index, +line, +best, +at, +ahead, +root, +book, +origin,
      +near, +end
    }:
      +c0 = {
        chain.Chain{
          links, size, index, line, best, at, ahead, root, book, origin, near,
          end
        } : chain.Chain
      }
      +own = chain.Chain.link(c0, place)
      +parent = chain.Chain.link(c0, chain.Link.prev(own))
      +l = chain.Link.hold(own, chain.Link.since(parent))
      +spent = chain.Link.spent(parent)
      +d = {chain.After{book, root, word.U64.zero(), spent, Nil{}} : chain.After}
      +txns = chain.Block.txns(b)
      +high = chain.Link.high(l)
      +m = chain.Txns.apply(txns, net, high, d)
      +fill = vm.Vm.fill(book)
      Made.go(net, c0, place, l, b, txns, high, d, m, fill, {==})


# A stranger's payment
# --------------------

# Binding after binding is binding once, each after the other.
def Bind.assoc(
  m: Result<&2, &2, exec.Stop, chain.After>,
  -A: chain.After -> Result<&2, &2, exec.Stop, chain.After>,
  -B: chain.After -> Result<&2, &2, exec.Stop, chain.After>,
  -C: chain.After -> Result<&2, &2, exec.Stop, chain.After>,
  h: @y: chain.After -> {
    A(y) == chain.Txns.apply.next(B(y), C) : Result<&2, &2, exec.Stop, chain.After>
  }
) -> {
  chain.Txns.apply.next(m, A)
  == chain.Txns.apply.next(chain.Txns.apply.next(m, B), C)
  : Result<&2, &2, exec.Stop, chain.After>
}:
  match m:
    case Fail{s}:
      {==}
    case Done{y}:
      h(y)

# Txns.apply of two lists one after the other: of the first, then of the second
# from what the first left.
def Txns.append(
  before: List<&2, tx.Tx>,
  +xs: List<&2, tx.Tx>,
  +net: tx.Net,
  +high: word.U64,
  d: chain.After
) -> {
  chain.Txns.apply(List.append(&2, tx.Tx, before, xs), net, high, d)
  == chain.Txns.apply.next(chain.Txns.apply(before, net, high, d), x => chain.Txns.apply(xs, net, high, x))
  : Result<&2, &2, exec.Stop, chain.After>
}:
  match before d:
    case Nil{} d:
      {==}
    case +t <> +before chain.After{+book, +root, +sum, +spent, +whys}:
      -R = Result<&2, &2, exec.Stop, chain.After>
      +d = {chain.After{book, root, sum, spent, whys} : chain.After}
      +m = chain.Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), exec.Tx.apply(net, book, root, t, high))
      -A = {y => chain.Txns.apply(List.append(&2, tx.Tx, before, xs), net, high, y) : chain.After -> R}
      -B = {y => chain.Txns.apply(before, net, high, y) : chain.After -> R}
      -C = {x => chain.Txns.apply(xs, net, high, x) : chain.After -> R}
      Bind.assoc(m, A, B, C, y => Txns.append(before, xs, net, high, y))

# A result that is a failure of the Tx itself (Why): no wait for a cell.
def Res.why(r: Result<&2, &2, exec.Stop, exec.Land>) -> Type:
  match r:
    case Fail{exec.Why{w}}:
      Unit
    case _:
      Empty

def Res.after(r: Result<&2, &2, exec.Stop, chain.After>) -> Type:
  match r:
    case Fail{exec.Why{w}}:
      Unit
    case _:
      Empty

def Maybe.some(m: Maybe<&2, Nat>) -> Bool:
  match m:
    case Some{x}:
      True{}
    case None{}:
      False{}

def Entry.some(m: Maybe<&2, state.Entry>) -> Bool:
  match m:
    case Some{x}:
      True{}
    case None{}:
      False{}

# The walk of a key that meets a far part leads to no leaf.
def Near.far(t: state.Tree, +key: hash.Hash, -at: Nat) -> (
  {state.Tree.wants(t, key) == Some{at} : Maybe<&2, Nat>} ->
  {state.Tree.near(t, key) == state.Void{} : state.Tree}
):
  match t:
    case state.Far{a}:
      e => {==}
    case state.Node{k, +bit, +z, +o}:
      -M = Maybe<&2, Nat>
      -T = state.Tree
      Bool.case(
        hash.Hash.bit(key, bit),
        b => ({word.Bool.if(M, b, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == Some{at} : M} ->
          {word.Bool.if(T, b, u => state.Tree.near(o, key), u => state.Tree.near(z, key)) == state.Void{} : T}),
        y => Near.far(o, key, at),
        n => Near.far(z, key, at)
      )
    case state.Leaf{k, a, b}:
      -G = {state.Tree.near(state.Leaf{k, a, b}, key) == state.Void{} : state.Tree}
      e => Empty.absurd(G, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{at}, e)))
    case state.Void{}:
      e => {==}

def Get.wants.go(
  +root: state.Tree, +addr: hash.Hash, -e: state.Entry, w: Maybe<&2, Nat>,
  eqw: {state.Tree.wants(root, state.Hash.key(addr)) == w : Maybe<&2, Nat>}
) -> (
  {state.State.get(root, addr) == Some{e} : Maybe<&2, state.Entry>} ->
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>}
):
  match w:
    case None{}:
      h => eqw
    case Some{at}:
      -E = Maybe<&2, state.Entry>
      -T = state.Tree
      +key = state.Hash.key(addr)
      h =>
        v = Near.far(root, key, at)(eqw)
        g = Equal.cong(T, E, x => state.Tree.get.go(x, addr), state.Tree.near(root, key), state.Void{}, v)
        n = Equal.trans(E, None{}, state.State.get(root, addr), Some{e}, Equal.sym(E, state.State.get(root, addr), None{}, g), h)
        -G = {state.Tree.wants(root, key) == None{} : Maybe<&2, Nat>}
        Empty.absurd(G, Bool.clash(Equal.cong(E, Bool, x => Entry.some(x), None{}, Some{e}, n)))

# An address whose entry the walk finds was met by no far part.
def Get.wants(+root: state.Tree, +addr: hash.Hash, -e: state.Entry) -> (
  {state.State.get(root, addr) == Some{e} : Maybe<&2, state.Entry>} ->
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>}
):
  Get.wants.go(root, addr, e, state.Tree.wants(root, state.Hash.key(addr)), {==})

# A Bool.if of failures whose last test fails is a failure (Why).
def Go.why(
  first: Bool, least: Bool, c: Bool,
  -done: Unit -> Result<&2, &2, exec.Stop, exec.Land>,
  -w1: String, -w2: String, -w3: String
) -> (
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  {c == False{} : Bool} ->
  Res.why(word.Bool.if(R, first, u => Fail{exec.Why{w1}}, u => word.Bool.if(R, least, u => Fail{exec.Why{w2}}, u => word.Bool.if(R, c, done, u => Fail{exec.Why{w3}}))))
):
  match first least c:
    case True{} least c:
      e => Unit{}
    case False{} True{} c:
      e => Unit{}
    case False{} False{} False{}:
      e => Unit{}
    case False{} False{} True{}:
      e => Empty.absurd(Res.why(done(Unit{})), Bool.clash(Equal.sym(Bool, True{}, False{}, e)))

# A stranger's Tx (its account's key, a signature that does not open to it)
# fails as itself: Tx.apply.go gives a Why.
def Tx.go_why(
  +net: tx.Net,
  -book: vm.Vm,
  -root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  +work: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +s: sign.Sign,
  +name: hash.Hash,
  -high: word.U64,
  +key: hash.Hash,
  +coin: word.U64,
  +nodes: Nat,
  toll: nanobend.Toll
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -user: Maybe<&2, state.Entry> = Some{state.User{key, coin}}
  {tx.Tx.signed(net, t, key) == False{} : Bool} ->
  Res.why(exec.Tx.apply.go(net, book, root, t, high, user, nodes, toll))
):
  match toll:
    case nanobend.Toll{owed, seen}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = exec.Tx.room(size, bytes)
      +w = word.U64.size(work)
      +o = Nat.add(owed, exec.Walk.work(nodes, 1n))
      +least = Nat.is_lt(w, exec.LEAST_WORK()) || Nat.is_lt(room, exec.LEAST_ROOM())
      +unpaid = Nat.is_lt(w, o)
      -left = Nat.sub(w, o)
      +c = tx.Tx.signed(net, t, key)
      -done = {u => exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen) : Unit -> R}
      -w1 = Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")
      +first = unpaid || word.U64.is_lt(coin, fees)
      Go.why(first, least, c, done, w1, "the work or the size is under a Tx's least", "the signature is not of the account's key")

# So does Tx.apply of it.
def Tx.apply_why(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, t: tx.Tx, +high: word.U64, +key: hash.Hash, +coin: word.U64
) -> (
  {state.State.get(root, laws.Laws.from(t)) == Some{state.User{key, coin}} : Maybe<&2, state.Entry>} ->
  {tx.Tx.signed(net, t, key) == False{} : Bool} ->
  Res.why(exec.Tx.apply(net, book, root, t, high))
):
  match t:
    case tx.Tx{+from, +next, +fees, +work, +size, +salt, +body, +s, +name}:
      -M = Maybe<&2, Nat>
      +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
      +k = state.Hash.key(from)
      +nodes = state.State.get.met(root, from)
      +toll = nanobend.Seen.reads(state.State.get.reads(root, from), nanobend.Seen.none(), 0n)
      +payer => stranger =>
        nw = Get.wants(root, from, state.User{key, coin})(payer)
        g = Tx.go_why(net, book, root, from, next, fees, work, size, salt, body, s, name, high, key, coin, nodes, toll)(stranger)
        -P = {x => Res.why(exec.Tx.apply.at(net, book, root, t, high, from, k, x)) : M -> Type}
        Equal.move(M, P, None{}, state.Tree.wants(root, k), Equal.sym(M, state.Tree.wants(root, k), None{}, nw), (
          %Equal.sym(Maybe<&2, state.Entry>, state.State.get(root, from), Some{state.User{key, coin}}, payer) : Res.why(exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll))
          g
        ))

# A Why of one Tx: Txns.then of it and the Txs after is that Why.
def Then.why(
  +rest: List<&2, tx.Tx>, +net: tx.Net, +high: word.U64, +t: tx.Tx, +d: chain.After,
  r: Result<&2, &2, exec.Stop, exec.Land>
) -> (Res.why(r) -> Res.after(Txns.then(rest, net, high, t, d, r))):
  match d r:
    case chain.After{bk, rt, sm, sp, ws} Fail{exec.Why{w}}:
      h => Unit{}
    case d Fail{exec.Want{at, key}}:
      h => h
    case d Fail{exec.Lack{at, ty}}:
      h => h
    case d Fail{exec.Stall{at, ty, ran, e, then}}:
      h => h
    case d Fail{exec.Hold{at, w, turns}}:
      h => h
    case d Fail{exec.Wants{at, k}}:
      h => h
    case d Done{land}:
      h => Empty.absurd(Res.after(Txns.then(rest, net, high, t, d, Done{land})), h)

# Chain.apply.go of a Why: the block is refused (Bad), not a wait.
def Refused.go(
  +c: chain.Chain,
  +place: U32,
  +l: chain.Link,
  +b: block.Block,
  m: Result<&2, &2, exec.Stop, chain.After>,
  +from: Nat
) -> (Res.after(m) -> {Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, m, from)) == chain.Bad{} : chain.Applied}):
  match m:
    case Fail{exec.Why{w}}:
      h => {==}
    case Fail{exec.Want{at, key}}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Fail{exec.Want{at, key}}, from)) == chain.Bad{} : chain.Applied}, h)
    case Fail{exec.Lack{at, ty}}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Fail{exec.Lack{at, ty}}, from)) == chain.Bad{} : chain.Applied}, h)
    case Fail{exec.Stall{at, ty, ran, e, then}}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Fail{exec.Stall{at, ty, ran, e, then}}, from)) == chain.Bad{} : chain.Applied}, h)
    case Fail{exec.Hold{at, w, turns}}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Fail{exec.Hold{at, w, turns}}, from)) == chain.Bad{} : chain.Applied}, h)
    case Fail{exec.Wants{at, k}}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Fail{exec.Wants{at, k}}, from)) == chain.Bad{} : chain.Applied}, h)
    case Done{a}:
      h => Empty.absurd({Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply.go(c, place, l, b, Done{a}, from)) == chain.Bad{} : chain.Applied}, h)

def laws.made_refuses(net, c, place, b, before, t, rest, book1, root1, sum, spent, whys, key, coin):
  match c:
    case chain.Chain{
      +links, +size, +index, +line, +best, +at, +ahead, +root, +book, +origin,
      +near, +end
    }:
      -M = Result<&2, &2, exec.Stop, chain.After>
      -L = List<&2, tx.Tx>
      +c0 = {
        chain.Chain{
          links, size, index, line, best, at, ahead, root, book, origin, near,
          end
        } : chain.Chain
      }
      +own = chain.Chain.link(c0, place)
      +parent = chain.Chain.link(c0, chain.Link.prev(own))
      +l = chain.Link.hold(own, chain.Link.since(parent))
      +d0 = {chain.After{book, root, word.U64.zero(), chain.Link.spent(parent), Nil{}} : chain.After}
      +high = chain.Link.high(l)
      +d = {chain.After{book1, root1, sum, spent, whys} : chain.After}
      +xs = {t <> rest : L}
      +fill = vm.Vm.fill(book)
      -k = {x => chain.Txns.apply(xs, net, high, x) : chain.After -> M}
      holds => led => payer => stranger =>
        a = Equal.cong(L, M, x => chain.Txns.apply(x, net, high, d0), chain.Block.txns(b), List.append(&2, tx.Tx, before, xs), holds)
        a = Equal.trans(M, chain.Txns.apply(chain.Block.txns(b), net, high, d0), chain.Txns.apply(List.append(&2, tx.Tx, before, xs), net, high, d0), chain.Txns.apply.next(chain.Txns.apply(before, net, high, d0), k), a, Txns.append(before, xs, net, high, d0))
        a = Equal.trans(M, chain.Txns.apply(chain.Block.txns(b), net, high, d0), chain.Txns.apply.next(chain.Txns.apply(before, net, high, d0), k), chain.Txns.apply.next(Done{d}, k), a, Equal.cong(M, M, x => chain.Txns.apply.next(x, k), chain.Txns.apply(before, net, high, d0), Done{d}, led))
        +r = exec.Tx.apply(net, book1, root1, t, high)
        n = Then.why(rest, net, high, t, d, r)(Tx.apply_why(net, book1, root1, t, high, key, coin)(payer)(stranger))
        m = Equal.move(M, x => Res.after(x), chain.Txns.apply(xs, net, high, d), chain.Txns.apply(chain.Block.txns(b), net, high, d0), Equal.sym(M, chain.Txns.apply(chain.Block.txns(b), net, high, d0), chain.Txns.apply(xs, net, high, d), a), n)
        Refused.go(c0, place, l, b, chain.Txns.apply(chain.Block.txns(b), net, high, d0), fill)(m)

# The work a run counts is its own
# --------------------------------
#
# A run given more work does the same steps: each cut that passed passes
# with the more (left + m is no less than the cost), and leaves m more.

def Equal.flip(-A: Type, -a: A, -b: A, e: {a == b : A}) -> {b == a : A}:
  %e : {_ == a : A}
  {==}

def Lt.zero(+x: Nat) -> {Nat.is_lt(x, 0n) == False{} : Bool}:
  match x:
    case 0n:
      {==}
    case 1n+p:
      {==}

def Sub.zero(+x: Nat) -> {Nat.sub(x, 0n) == x : Nat}:
  match x:
    case 0n:
      {==}
    case 1n+p:
      {==}

def Lt.add(+l: Nat, +k: Nat, +m: Nat) -> (
  {Nat.is_lt(l, k) == False{} : Bool} -> {Nat.is_lt(Nat.add(l, m), k) == False{} : Bool}
):
  match l k:
    case l 0n:
      e => Lt.zero(Nat.add(l, m))
    case 0n 1n+q:
      e => Empty.absurd({Nat.is_lt(m, 1n+q) == False{} : Bool}, Bool.differ(e))
    case 1n+p 1n+q:
      e => Lt.add(p, q, m)(e)

def Sub.add(+l: Nat, +k: Nat, +m: Nat) -> (
  {Nat.is_lt(l, k) == False{} : Bool} ->
  {Nat.sub(Nat.add(l, m), k) == Nat.add(Nat.sub(l, k), m) : Nat}
):
  match l k:
    case l 0n:
      e =>
        %Sub.zero(l) : {Nat.sub(Nat.add(l, m), 0n) == Nat.add(_, m) : Nat}
        Sub.zero(Nat.add(l, m))
    case 0n 1n+q:
      e => Empty.absurd({Nat.sub(m, 1n+q) == Nat.add(0n, m) : Nat}, Bool.differ(e))
    case 1n+p 1n+q:
      e => Sub.add(p, q, m)(e)

# b and c are one if h is not cold (a cold heat ends the run: nothing more is
# said of it than b == b).
def Hot.eq(-A: Type, h: nanobend.Heat, b: A, c: A) -> Type:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {b == c : A}
    case nanobend.Cold{why}:
      {b == b : A}

# Two heats, the second the first with m more, unless the first is cold.
def H.own(+a: nanobend.Heat, b: nanobend.Heat, +m: Nat) -> Type:
  Hot.eq(nanobend.Heat, a, b, laws.Heat.more(a, m))

def Cut.own.go(
  less: Bool, +left: Nat, +k: Nat, +m: Nat, -cells: Nat, -held: Nat, -peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen,
  +e: {Nat.is_lt(left, k) == less : Bool}
) -> H.own(
  nanobend.Heat.short(less, nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen}),
  nanobend.Heat.cut(Nat.add(left, m), k, nanobend.Heat{Nat.sub(Nat.add(left, m), k), cells, held, peak, many, most, seen}),
  m
):
  match less:
    case True{}:
      {==}
    case False{}:
      -l2 = Nat.add(left, m)
      -lt = Nat.is_lt(l2, k)
      f = Equal.flip(Bool, lt, False{}, Lt.add(left, k, m)(e))
      %f : {nanobend.Heat.short(_, nanobend.Heat{Nat.sub(l2, k), cells, held, peak, many, most, seen}) == laws.Heat.more(nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen}, m) : nanobend.Heat}
      g = Equal.flip(Nat, Nat.sub(l2, k), Nat.add(Nat.sub(left, k), m), Sub.add(left, k, m)(e))
      %g : {nanobend.Heat{_, cells, held, peak, many, most, seen} == laws.Heat.more(nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen}, m) : nanobend.Heat}
      {==}

# A cut of k: cold, or m more after it when m more before it.
def Cut.own(
  +left: Nat, +k: Nat, +m: Nat, -cells: Nat, -held: Nat, -peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen
) -> H.own(
  nanobend.Heat.cut(left, k, nanobend.Heat{Nat.sub(left, k), cells, held, peak, many, most, seen}),
  nanobend.Heat.cut(Nat.add(left, m), k, nanobend.Heat{Nat.sub(Nat.add(left, m), k), cells, held, peak, many, most, seen}),
  m
):
  Cut.own.go(Nat.is_lt(left, k), left, k, m, cells, held, peak, many, most, seen, {==})

def H.pay.own(+h1: nanobend.Heat, -h2: nanobend.Heat, +k: Nat, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.pay(h1, k), nanobend.Heat.pay(h2, k), m):
  match h1:
    case nanobend.Heat{+left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        H.own(nanobend.Heat.pay(nanobend.Heat{left, cells, held, peak, many, most, seen}, k), nanobend.Heat.pay(_, k), m)
      Cut.own(left, k, m, cells, held, peak, many, most, seen)
    case nanobend.Cold{why}:
      {==}

def Far.own(far: Bool, -n1: nanobend.Heat, -n2: nanobend.Heat, +m: Nat, hh: H.own(n1, n2, m)) ->
  H.own(nanobend.Heat.far(far, n1), nanobend.Heat.far(far, n2), m):
  match far:
    case True{}:
      {==}
    case False{}:
      hh

def H.deep.own(+h1: nanobend.Heat, -h2: nanobend.Heat, +d: Nat, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.deep(h1, d), nanobend.Heat.deep(h2, d), m):
  match h1:
    case nanobend.Heat{+left, cells, held, peak, many, +most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        H.own(nanobend.Heat.deep(nanobend.Heat{left, cells, held, peak, many, most, seen}, d), nanobend.Heat.deep(_, d), m)
      +past = Nat.is_lt(most, d)
      +cost = Nat.sub(d, most)
      -top = Bool.pick(Nat, past, d, most)
      -l2 = Nat.add(left, m)
      -n1 = nanobend.Heat.cut(left, cost, nanobend.Heat{Nat.sub(left, cost), cells, held, peak, many, top, seen})
      -n2 = nanobend.Heat.cut(l2, cost, nanobend.Heat{Nat.sub(l2, cost), cells, held, peak, many, top, seen})
      Far.own(past && Nat.is_lt(nanobend.DEEP_MOST(), d), n1, n2, m, Cut.own(left, cost, m, cells, held, peak, many, top, seen))
    case nanobend.Cold{why}:
      {==}

def H.call.own(last: Bool, +h1: nanobend.Heat, -h2: nanobend.Heat, +o: Nat, +d: Nat, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.call(last, h1, o, d), nanobend.Heat.call(last, h2, o, d), m):
  match last:
    case True{}:
      H.pay.own(h1, h2, Nat.add(o, nanobend.W_MAT()), m, hh)
    case False{}:
      +k = Nat.add(o, nanobend.W_MAT())
      H.deep.own(nanobend.Heat.pay(h1, k), nanobend.Heat.pay(h2, k), d, m, H.pay.own(h1, h2, k, m, hh))

def H.built.own(
  +left: Nat, -cells: Nat, +held: Nat, +peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, -seen: nanobend.Seen, +m: Nat
) -> H.own(
  nanobend.Heat.built(left, cells, held, peak, many, most, seen),
  nanobend.Heat.built(Nat.add(left, m), cells, held, peak, many, most, seen),
  m
):
  +grows = Nat.is_eq(held, peak)
  +cost = Bool.pick(Nat, grows, nanobend.W_PEAK(), 0n)
  -top = Bool.pick(Nat, grows, 1n+peak, peak)
  Cut.own(left, cost, m, 1n+cells, 1n+held, top, many, most, seen)

def H.use.own(dup: Bool, +h1: nanobend.Heat, -h2: nanobend.Heat, -v: nanobend.Val, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.use(dup, h1, v), nanobend.Heat.use(dup, h2, v), m):
  match dup h1:
    case True{} nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        H.own(nanobend.Heat.use(True{}, nanobend.Heat{left, cells, held, peak, many, most, seen}, v), nanobend.Heat.use(True{}, _, v), m)
      {==}
    case True{} nanobend.Cold{why}:
      {==}
    case False{} h1:
      hh

def H.erase_end.own(+left: Nat, -cells: Nat, -peak: Nat, -most: Nat, -seen: nanobend.Seen, g: nanobend.Gone, +m: Nat) ->
  H.own(
    nanobend.Heat.erase.end(left, cells, peak, most, seen, g),
    nanobend.Heat.erase.end(Nat.add(left, m), cells, peak, most, seen, g),
    m
  ):
  match g:
    case nanobend.Gone{+n, held, many}:
      Cut.own(left, Nat.mul(n, nanobend.W_FREE()), m, cells, held, peak, many, most, seen)

def H.erase.own(+gas: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +vs: List<&2, nanobend.Val>, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.erase(gas, h1, vs), nanobend.Heat.erase(gas, h2, vs), m):
  match h1:
    case nanobend.Heat{+left, cells, +held, peak, +many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        H.own(nanobend.Heat.erase(gas, nanobend.Heat{left, cells, held, peak, many, most, seen}, vs), nanobend.Heat.erase(gas, _, vs), m)
      H.erase_end.own(left, cells, peak, most, seen, nanobend.Vals.erase(gas, vs, 0n, held, many), m)
    case nanobend.Cold{why}:
      {==}

def H.read_end.own(
  +left: Nat, -cells: Nat, -held: Nat, -peak: Nat, -many: nanobend.Trie<Nat>, -most: Nat, l: nanobend.Toll, +m: Nat
) -> H.own(
  nanobend.Heat.read.end(left, cells, held, peak, many, most, l),
  nanobend.Heat.read.end(Nat.add(left, m), cells, held, peak, many, most, l),
  m
):
  match l:
    case nanobend.Toll{+work, seen}:
      Cut.own(left, work, m, cells, held, peak, many, most, seen)

def H.take_kept.own(+at: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  H.own(nanobend.Heat.take.kept(at, h1), nanobend.Heat.take.kept(at, h2), m):
  match h1:
    case nanobend.Heat{+left, cells, held, peak, many, most, +seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        H.own(nanobend.Heat.take.kept(at, nanobend.Heat{left, cells, held, peak, many, most, seen}), nanobend.Heat.take.kept(at, _), m)
      H.read_end.own(left, cells, held, peak, many, most, nanobend.Seen.read(seen, at), m)
    case nanobend.Cold{why}:
      {==}

# Two parts read, the second's heat the first's with m more.
def P.own(+a: nanobend.Parts, b: nanobend.Parts, +m: Nat) -> Type:
  match a:
    case nanobend.Parts{x, y, h}:
      Hot.eq(nanobend.Parts, h, b, nanobend.Parts{x, y, laws.Heat.more(h, m)})

def P.lift(-x: nanobend.Val, -y: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  P.own(nanobend.Parts{x, y, h1}, nanobend.Parts{x, y, h2}, m):
  match h1:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        P.own(nanobend.Parts{x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}}, nanobend.Parts{x, y, _}, m)
      {==}
    case nanobend.Cold{why}:
      {==}

def H.take_end.own(
  alone: Bool, +x: nanobend.Val, +y: nanobend.Val, +at: Nat, +more: Nat, +left: Nat, +cells: Nat, +held: Nat,
  +peak: Nat, +many: nanobend.Trie<Nat>, +most: Nat, +seen: nanobend.Seen, +m: Nat
) -> P.own(
  nanobend.Heat.take.end(alone, x, y, at, more, left, cells, held, peak, many, most, seen),
  nanobend.Heat.take.end(alone, x, y, at, more, Nat.add(left, m), cells, held, peak, many, most, seen),
  m
):
  match alone:
    case True{}:
      +cost = nanobend.Rung.work(peak)
      +l2 = Nat.add(left, m)
      +n1 = nanobend.Heat.cut(left, cost, nanobend.Heat{Nat.sub(left, cost), cells, Nat.sub(held, 1n), peak, many, most, seen})
      +n2 = nanobend.Heat.cut(l2, cost, nanobend.Heat{Nat.sub(l2, cost), cells, Nat.sub(held, 1n), peak, many, most, seen})
      P.lift(x, y, n1, n2, m, Cut.own(left, cost, m, cells, Nat.sub(held, 1n), peak, many, most, seen))
    case False{}:
      +cost = nanobend.Rung.work(peak)
      +l2 = Nat.add(left, m)
      +k = nanobend.Val.share(y, nanobend.Val.share(x, nanobend.Holds.set(many, at, Nat.sub(more, 1n))))
      +n1 = nanobend.Heat.cut(left, cost, nanobend.Heat{Nat.sub(left, cost), cells, held, peak, k, most, seen})
      +n2 = nanobend.Heat.cut(l2, cost, nanobend.Heat{Nat.sub(l2, cost), cells, held, peak, k, most, seen})
      P.lift(x, y, n1, n2, m, Cut.own(left, cost, m, cells, held, peak, k, most, seen))

def H.take_born.own(+at: Nat, +x: nanobend.Val, +y: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  P.own(nanobend.Heat.take.born(at, x, y, h1), nanobend.Heat.take.born(at, x, y, h2), m):
  match h1:
    case nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        P.own(nanobend.Heat.take.born(at, x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}), nanobend.Heat.take.born(at, x, y, _), m)
      +more = nanobend.Holds.get(many, at)
      H.take_end.own(Nat.is_eq(more, 0n), x, y, at, more, left, cells, held, peak, many, most, seen, m)
    case nanobend.Cold{why}:
      {==}

def H.took.own(c: nanobend.Cell, +x: nanobend.Val, +y: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  P.own(nanobend.Heat.took(c, x, y, h1), nanobend.Heat.took(c, x, y, h2), m):
  match c:
    case nanobend.CKept{+at}:
      P.lift(x, y, nanobend.Heat.take.kept(at, h1), nanobend.Heat.take.kept(at, h2), m, H.take_kept.own(at, h1, h2, m, hh))
    case nanobend.CBorn{+at}:
      H.take_born.own(at, x, y, h1, h2, m, hh)
    case nanobend.CBare{}:
      P.lift(x, y, h1, h2, m, hh)

def H.arm.own(none: Bool, -info: nanobend.Info, -x: Bool, +c: nanobend.Cell, +v: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  P.own(nanobend.Heat.arm(none, info, x, c, v, h1), nanobend.Heat.arm(none, info, x, c, v, h2), m):
  match none:
    case True{}:
      {==}
    case False{}:
      H.took.own(c, v, nanobend.VOne{}, h1, h2, m, hh)

# Two signed values, the second's heat the first's with m more.
def Sg.own(+a: nanobend.Signed, b: nanobend.Signed, +m: Nat) -> Type:
  match a:
    case nanobend.Signed{v, h}:
      Hot.eq(nanobend.Signed, h, b, nanobend.Signed{v, laws.Heat.more(h, m)})

def Sg.lift(-v: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  Sg.own(nanobend.Signed{v, h1}, nanobend.Signed{v, h2}, m):
  match h1:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        Sg.own(nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}, nanobend.Signed{v, _}, m)
      {==}
    case nanobend.Cold{why}:
      {==}

def H.box.own(-x: Bool, -v: nanobend.Val, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  Sg.own(nanobend.Val.box(x, v, h1), nanobend.Val.box(x, v, h2), m):
  match h1:
    case nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        Sg.own(nanobend.Val.box(x, v, nanobend.Heat{left, cells, held, peak, many, most, seen}), nanobend.Val.box(x, v, _), m)
      +b1 = nanobend.Heat.built(left, cells, held, peak, many, most, seen)
      +b2 = nanobend.Heat.built(Nat.add(left, m), cells, held, peak, many, most, seen)
      Sg.lift(nanobend.VInj{nanobend.CBorn{cells}, x, v}, b1, b2, m, H.built.own(left, cells, held, peak, many, most, seen, m))
    case nanobend.Cold{why}:
      {==}

def H.run.own(+h: nanobend.Heat, +m: Nat) ->
  H.own(nanobend.Heat.run(h), nanobend.Heat.run(laws.Heat.more(h, m)), m):
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {==}
    case nanobend.Cold{why}:
      {==}

# The heat of a step, and the step with m more.
def S.heat(s: nanobend.Step) -> nanobend.Heat:
  match s:
    case nanobend.Walk{t, f, d, o, h}:
      h
    case nanobend.Eval{t, n, f, d, o, h}:
      h
    case nanobend.Give{v, f, o, h}:
      h
    case nanobend.Need{at, t, s, w}:
      nanobend.Heat.start(0n)

# Two steps, the second the first with m more, unless the first is cold.
def S.own(+a: nanobend.Step, b: nanobend.Step, +m: Nat) -> Type:
  Hot.eq(nanobend.Step, S.heat(a), b, laws.Step.more(a, m))

def W.lift(-t: nanobend.Term, -f: nanobend.Frame, -d: Nat, -o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Walk{t, f, d, o, h1}, nanobend.Walk{t, f, d, o, h2}, m):
  match h1:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        S.own(nanobend.Walk{t, f, d, o, nanobend.Heat{left, cells, held, peak, many, most, seen}}, nanobend.Walk{t, f, d, o, _}, m)
      {==}
    case nanobend.Cold{why}:
      {==}

def E.lift(-t: nanobend.Term, -n: Nat, -f: nanobend.Frame, -d: Nat, -o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Eval{t, n, f, d, o, h1}, nanobend.Eval{t, n, f, d, o, h2}, m):
  match h1:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        S.own(nanobend.Eval{t, n, f, d, o, nanobend.Heat{left, cells, held, peak, many, most, seen}}, nanobend.Eval{t, n, f, d, o, _}, m)
      {==}
    case nanobend.Cold{why}:
      {==}

def G.lift(-v: nanobend.Val, -f: nanobend.Frame, -o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Give{v, f, o, h1}, nanobend.Give{v, f, o, h2}, m):
  match h1:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        S.own(nanobend.Give{v, f, o, nanobend.Heat{left, cells, held, peak, many, most, seen}}, nanobend.Give{v, f, o, _}, m)
      {==}
    case nanobend.Cold{why}:
      {==}

def S.get_walk.own(
  -a: nanobend.Term, p1: nanobend.Parts, -p2: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32,
  -rest: nanobend.Val, -d: Nat, -o: Nat, +m: Nat, hp: P.own(p1, p2, m)
) -> S.own(nanobend.Get.walk(a, p1, info, vars, size, rest, d, o), nanobend.Get.walk(a, p2, info, vars, size, rest, d, o), m):
  match p1:
    case nanobend.Parts{x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}}:
      %Equal.flip(nanobend.Parts, p2, nanobend.Parts{x, y, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m)}, hp) :
        S.own(nanobend.Get.walk(a, nanobend.Parts{x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}}, info, vars, size, rest, d, o), nanobend.Get.walk(a, _, info, vars, size, rest, d, o), m)
      {==}
    case nanobend.Parts{x, y, nanobend.Cold{why}}:
      {==}

def S.mat_walk.own(
  -a: nanobend.Term, p1: nanobend.Parts, -p2: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32,
  -rest: nanobend.Val, -d: Nat, -o: Nat, +m: Nat, hp: P.own(p1, p2, m)
) -> S.own(nanobend.Mat.walk(a, p1, info, vars, size, rest, d, o), nanobend.Mat.walk(a, p2, info, vars, size, rest, d, o), m):
  match p1:
    case nanobend.Parts{x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}}:
      %Equal.flip(nanobend.Parts, p2, nanobend.Parts{x, y, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m)}, hp) :
        S.own(nanobend.Mat.walk(a, nanobend.Parts{x, y, nanobend.Heat{left, cells, held, peak, many, most, seen}}, info, vars, size, rest, d, o), nanobend.Mat.walk(a, _, info, vars, size, rest, d, o), m)
      {==}
    case nanobend.Parts{x, y, nanobend.Cold{why}}:
      {==}

def H.refl(+h: nanobend.Heat, +m: Nat) -> H.own(h, laws.Heat.more(h, m), m):
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {==}
    case nanobend.Cold{why}:
      {==}

def S.get_step.own(-at: U32, -a: nanobend.Term, f: nanobend.Frame, -d: Nat, +o: Nat, +h1: nanobend.Heat, +m: Nat) ->
  S.own(nanobend.Get.step(at, a, f, d, o, h1), nanobend.Get.step(at, a, f, d, o, laws.Heat.more(h1, m)), m):
  match f:
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VFar{k, t}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VTup{+cell, +x, +y}, rest}}:
      S.get_walk.own(a, nanobend.Heat.took(cell, x, y, h1), nanobend.Heat.took(cell, x, y, laws.Heat.more(h1, m)), info, vars, size, rest, d, Nat.add(o, nanobend.W_STEP()), m, H.took.own(cell, x, y, h1, laws.Heat.more(h1, m), m, H.refl(h1, m)))
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VNum{q1}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VNum{q1}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VInj{r1, r2, r3}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VInj{r1, r2, r3}, rest}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VRow{r1, r2, r3}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VRow{r1, r2, r3}, rest}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, Nat.add(o, nanobend.W_STEP()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))

def S.mat_step.own(-at: U32, +a: nanobend.Term, +b: nanobend.Term, f: nanobend.Frame, -d: Nat, +o: Nat, +h1: nanobend.Heat, +m: Nat) ->
  S.own(nanobend.Mat.step(at, a, b, f, d, o, h1), nanobend.Mat.step(at, a, b, f, d, o, laws.Heat.more(h1, m)), m):
  match f:
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VFar{k, t}, rest}}:
      {==}
    case nanobend.Frame{+info, vars, size, nanobend.VTup{c, nanobend.VInj{+cell, +x, +v}, rest}}:
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +none = nanobend.Term.is_non(arm)
      S.mat_walk.own(arm, nanobend.Heat.arm(none, info, x, cell, v, h1), nanobend.Heat.arm(none, info, x, cell, v, laws.Heat.more(h1, m)), info, vars, size, rest, d, Nat.add(o, nanobend.W_MAT()), m, H.arm.own(none, info, x, cell, v, h1, laws.Heat.more(h1, m), m, H.refl(h1, m)))
    case nanobend.Frame{+info, vars, size, nanobend.VTup{c, nanobend.VRow{n, +bits, v}, rest}}:
      +x = nanobend.Val.bit(bits, 0n)
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +w = nanobend.Val.peel(n, bits, v)
      +none = nanobend.Term.is_non(arm)
      S.mat_walk.own(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h1), nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, laws.Heat.more(h1, m)), info, vars, size, rest, d, Nat.add(o, nanobend.W_MAT()), m, H.arm.own(none, info, x, nanobend.CBare{}, w, h1, laws.Heat.more(h1, m), m, H.refl(h1, m)))
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VNum{q1}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VNum{q1}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VOne{}, rest}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VNum{r1}, rest}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VTup{r1, r2, r3}, rest}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VTup{c, nanobend.VTup{r1, r2, r3}, rest}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))
    case nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}:
      W.lift(a, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, Nat.add(o, nanobend.W_MAT()), h1, laws.Heat.more(h1, m), m, H.refl(h1, m))

def S.var_give.own(dup: Bool, +v: nanobend.Val, -f: nanobend.Frame, +o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Var.give(dup, v, f, o, h1), nanobend.Var.give(dup, v, f, o, h2), m):
  match dup:
    case True{}:
      +cells = nanobend.Val.cells(v)
      -o2 = Bool.pick(Nat, cells, Nat.add(o, nanobend.W_STEP()), o)
      G.lift(v, f, o2, nanobend.Heat.use(cells, h1, v), nanobend.Heat.use(cells, h2, v), m, H.use.own(cells, h1, h2, v, m, hh))
    case False{}:
      G.lift(v, f, o, h1, h2, m, hh)

def S.var_end.own(+b: Bool, t: nanobend.Took, -info: nanobend.Info, -size: U32, -todo: nanobend.Val, +o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Frame.var.end(b, t, info, size, todo, o, h1), nanobend.Frame.var.end(b, t, info, size, todo, o, h2), m):
  match t:
    case nanobend.Took{nanobend.Slot{+val, +mark}, vars}:
      S.var_give.own(U32.is_eq(mark, 2) && b, val, nanobend.Frame{info, vars, size, todo}, o, h1, h2, m, hh)

def S.var.own(+x: U32, +b: Bool, f: nanobend.Frame, +o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Frame.var(x, b, f, o, h1), nanobend.Frame.var(x, b, f, o, h2), m):
  match f:
    case nanobend.Frame{info, +vars, size, todo}:
      +k = U32.to_nat(x)
      S.var_end.own(b, nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b), info, size, todo, o, h1, h2, m, hh)

def S.eval_step.own(t: nanobend.Term, -n: Nat, f: nanobend.Frame, -d: Nat, +o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Eval.step(t, n, f, d, o, h1), nanobend.Eval.step(t, n, f, d, o, h2), m):
  match t:
    case nanobend.Var{at, +x, +b}:
      S.var.own(x, b, f, o, h1, h2, m, hh)
    case nanobend.Num{at, x}:
      G.lift(nanobend.VNum{x}, f, Nat.add(o, nanobend.W_STEP()), h1, h2, m, hh)
    case nanobend.One{at}:
      G.lift(nanobend.VOne{}, f, o, h1, h2, m, hh)
    case nanobend.Non{}:
      E.lift(nanobend.Non{}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Inj{q1, q2, q3}:
      E.lift(nanobend.Inj{q1, q2, q3}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Tup{q1, q2, q3}:
      E.lift(nanobend.Tup{q1, q2, q3}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Cal{q1, q2, q3, q4}:
      E.lift(nanobend.Cal{q1, q2, q3, q4}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Opr{q1, q2, q3, q4}:
      E.lift(nanobend.Opr{q1, q2, q3, q4}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Lam{q1, q2, q3, q4}:
      E.lift(nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Uni{q1, q2}:
      E.lift(nanobend.Uni{q1, q2}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Get{q1, q2}:
      E.lift(nanobend.Get{q1, q2}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Mat{q1, q2, q3}:
      E.lift(nanobend.Mat{q1, q2, q3}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Bod{q1, q2, q3}:
      E.lift(nanobend.Bod{q1, q2, q3}, n, f, d, o, h1, h2, m, hh)
    case nanobend.Sig{q1, q2, q3, q4, q5}:
      E.lift(nanobend.Sig{q1, q2, q3, q4, q5}, n, f, d, o, h1, h2, m, hh)

def S.body_erase.own(+gas: Nat, drop: List<&2, U32>, r: nanobend.Dropped, -a: nanobend.Term, -d: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Body.erase(gas, drop, r, a, d, h1), nanobend.Body.erase(gas, drop, r, a, d, h2), m):
  match drop r:
    case Nil{} nanobend.Dropped{f, +vs, o}:
      W.lift(a, f, d, o, nanobend.Heat.erase(gas, h1, vs), nanobend.Heat.erase(gas, h2, vs), m, H.erase.own(gas, h1, h2, vs, m, hh))
    case Con{+i, rest} r:
      S.body_erase.own(gas, rest, nanobend.Body.drop(i, r), a, d, h1, h2, m, hh)

def S.val_tup.own(-a: nanobend.Val, -b: nanobend.Val, -f: nanobend.Frame, -o: Nat, +h1: nanobend.Heat, -h2: nanobend.Heat, +m: Nat, hh: H.own(h1, h2, m)) ->
  S.own(nanobend.Val.tup(a, b, f, o, h1), nanobend.Val.tup(a, b, f, o, h2), m):
  match h1:
    case nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      %Equal.flip(nanobend.Heat, h2, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, m), hh) :
        S.own(nanobend.Val.tup(a, b, f, o, nanobend.Heat{left, cells, held, peak, many, most, seen}), nanobend.Val.tup(a, b, f, o, _), m)
      +b1 = nanobend.Heat.built(left, cells, held, peak, many, most, seen)
      +b2 = nanobend.Heat.built(Nat.add(left, m), cells, held, peak, many, most, seen)
      G.lift(nanobend.VTup{nanobend.CBorn{cells}, a, b}, f, o, b1, b2, m, H.built.own(left, cells, held, peak, many, most, seen, m))
    case nanobend.Cold{why}:
      {==}


# A cold value under signs gives a cold step.
def Wrap.cold(+gas: Nat, +n: Nat, +room: Nat, -v: nanobend.Val, -w: String, +bits: U32, -f: nanobend.Frame, -o: Nat) ->
  {S.heat(nanobend.Val.wrap(gas, n, room, nanobend.Signed{v, nanobend.Cold{w}}, bits, f, o)) == nanobend.Cold{w} : nanobend.Heat}:
  match gas n room:
    case _ 0n _:
      {==}
    case 1n+g 1n+q 0n:
      +k = q
      Wrap.cold(g, k, 19n, v, w, nanobend.Val.low(bits, k), f, o)
    case 1n+g 1n+q 1n+r:
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      -row = {nanobend.VRow{t, U32.shrn(bits, rest), v} : nanobend.Val}
      Wrap.cold(g, rest, Nat.sub(room, t), row, w, nanobend.Val.low(bits, rest), f, o)
    case 0n 1n+q room:
      {==}

def S.val_wrap.own(+gas: Nat, +n: Nat, +room: Nat, s1: nanobend.Signed, -s2: nanobend.Signed, +bits: U32, -f: nanobend.Frame, -o: Nat, +mo: Nat, hs: Sg.own(s1, s2, mo)) ->
  S.own(nanobend.Val.wrap(gas, n, room, s1, bits, f, o), nanobend.Val.wrap(gas, n, room, s2, bits, f, o), mo):
  match gas n room s1:
    case _ 0n _ nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}:
      %Equal.flip(nanobend.Signed, s2, nanobend.Signed{v, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, mo)}, hs) :
        S.own(nanobend.Val.wrap(gas, 0n, room, nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}, bits, f, o), nanobend.Val.wrap(gas, 0n, room, _, bits, f, o), mo)
      {==}
    case _ 0n _ nanobend.Signed{v, nanobend.Cold{why}}:
      {==}
    case 1n+g 1n+q 0n nanobend.Signed{+v, nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}}:
      %Equal.flip(nanobend.Signed, s2, nanobend.Signed{v, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, mo)}, hs) :
        S.own(nanobend.Val.wrap(1n+g, 1n+q, 0n, nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}, bits, f, o), nanobend.Val.wrap(1n+g, 1n+q, 0n, _, bits, f, o), mo)
      +k = q
      +h = {nanobend.Heat{left, cells, held, peak, many, most, seen} : nanobend.Heat}
      +bit = nanobend.Val.bit(bits, k)
      +low = nanobend.Val.low(bits, k)
      +hm = laws.Heat.more(h, mo)
      S.val_wrap.own(g, k, 19n, nanobend.Val.box(bit, v, h), nanobend.Val.box(bit, v, hm), low, f, o, mo, H.box.own(bit, v, h, hm, mo, H.refl(h, mo)))
    case 1n+g 1n+q 0n nanobend.Signed{v, nanobend.Cold{why}}:
      %Equal.flip(nanobend.Heat, S.heat(nanobend.Val.wrap(1n+g, 1n+q, 0n, nanobend.Signed{v, nanobend.Cold{why}}, bits, f, o)), nanobend.Cold{why}, Wrap.cold(1n+g, 1n+q, 0n, v, why, bits, f, o)) :
        Hot.eq(nanobend.Step, _, nanobend.Val.wrap(1n+g, 1n+q, 0n, s2, bits, f, o), laws.Step.more(nanobend.Val.wrap(1n+g, 1n+q, 0n, nanobend.Signed{v, nanobend.Cold{why}}, bits, f, o), mo))
      {==}
    case 1n+g 1n+q 1n+r nanobend.Signed{+v, nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}}:
      %Equal.flip(nanobend.Signed, s2, nanobend.Signed{v, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, mo)}, hs) :
        S.own(nanobend.Val.wrap(1n+g, 1n+q, 1n+r, nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}, bits, f, o), nanobend.Val.wrap(1n+g, 1n+q, 1n+r, _, bits, f, o), mo)
      +h = {nanobend.Heat{left, cells, held, peak, many, most, seen} : nanobend.Heat}
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      +row = {nanobend.VRow{t, U32.shrn(bits, rest), v} : nanobend.Val}
      +hm = laws.Heat.more(h, mo)
      S.val_wrap.own(g, rest, Nat.sub(room, t), nanobend.Signed{row, h}, nanobend.Signed{row, hm}, nanobend.Val.low(bits, rest), f, o, mo, Sg.lift(row, h, hm, mo, H.refl(h, mo)))
    case 1n+g 1n+q 1n+r nanobend.Signed{v, nanobend.Cold{why}}:
      %Equal.flip(nanobend.Heat, S.heat(nanobend.Val.wrap(1n+g, 1n+q, 1n+r, nanobend.Signed{v, nanobend.Cold{why}}, bits, f, o)), nanobend.Cold{why}, Wrap.cold(1n+g, 1n+q, 1n+r, v, why, bits, f, o)) :
        Hot.eq(nanobend.Step, _, nanobend.Val.wrap(1n+g, 1n+q, 1n+r, s2, bits, f, o), laws.Step.more(nanobend.Val.wrap(1n+g, 1n+q, 1n+r, nanobend.Signed{v, nanobend.Cold{why}}, bits, f, o), mo))
      {==}
    case 0n 1n+q room nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}:
      %Equal.flip(nanobend.Signed, s2, nanobend.Signed{v, laws.Heat.more(nanobend.Heat{left, cells, held, peak, many, most, seen}, mo)}, hs) :
        S.own(nanobend.Val.wrap(0n, 1n+q, room, nanobend.Signed{v, nanobend.Heat{left, cells, held, peak, many, most, seen}}, bits, f, o), nanobend.Val.wrap(0n, 1n+q, room, _, bits, f, o), mo)
      {==}
    case 0n 1n+q room nanobend.Signed{v, nanobend.Cold{why}}:
      {==}

def S.val_signs_row.own(c: nanobend.Val, +v: nanobend.Val, +n: Nat, +bits: U32, -f: nanobend.Frame, +o: Nat, +h1: nanobend.Heat, +mo: Nat) ->
  S.own(nanobend.Val.signs.row(c, v, n, bits, f, o, h1), nanobend.Val.signs.row(c, v, n, bits, f, o, laws.Heat.more(h1, mo)), mo):
  match c:
    case nanobend.VFar{at, t}:
      {==}
    case nanobend.VOne{}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap.own(64n, n, room, nanobend.Signed{v, h1}, nanobend.Signed{v, laws.Heat.more(h1, mo)}, bits, f, Nat.add(o, nanobend.W_STEP()), mo, Sg.lift(v, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))
    case nanobend.VNum{q1}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap.own(64n, n, room, nanobend.Signed{v, h1}, nanobend.Signed{v, laws.Heat.more(h1, mo)}, bits, f, Nat.add(o, nanobend.W_STEP()), mo, Sg.lift(v, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))
    case nanobend.VTup{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap.own(64n, n, room, nanobend.Signed{v, h1}, nanobend.Signed{v, laws.Heat.more(h1, mo)}, bits, f, Nat.add(o, nanobend.W_STEP()), mo, Sg.lift(v, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))
    case nanobend.VInj{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap.own(64n, n, room, nanobend.Signed{v, h1}, nanobend.Signed{v, laws.Heat.more(h1, mo)}, bits, f, Nat.add(o, nanobend.W_STEP()), mo, Sg.lift(v, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))
    case nanobend.VRow{q1, q2, q3}:
      +k = nanobend.Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k))
      S.val_wrap.own(64n, n, room, nanobend.Signed{v, h1}, nanobend.Signed{v, laws.Heat.more(h1, mo)}, bits, f, Nat.add(o, nanobend.W_STEP()), mo, Sg.lift(v, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))

def S.val_signs.own(+v: nanobend.Val, +n: Nat, +bits: U32, -f: nanobend.Frame, +o: Nat, +h1: nanobend.Heat, +mo: Nat) ->
  S.own(nanobend.Val.signs(v, n, bits, f, o, h1), nanobend.Val.signs(v, n, bits, f, o, laws.Heat.more(h1, mo)), mo):
  match v n:
    case nanobend.VNum{+x} 1n+q:
      +k = q
      +bit = nanobend.Val.bit(bits, k)
      +low = nanobend.Val.low(bits, k)
      S.val_wrap.own(64n, k, 19n, nanobend.Val.box(bit, nanobend.VNum{x}, h1), nanobend.Val.box(bit, nanobend.VNum{x}, laws.Heat.more(h1, mo)), low, f, Nat.add(o, nanobend.W_STEP()), mo, H.box.own(bit, nanobend.VNum{x}, h1, laws.Heat.more(h1, mo), mo, H.refl(h1, mo)))
    case nanobend.VNum{q1} 0n:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)
    case nanobend.VOne{} q0:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)
    case nanobend.VTup{q1, q2, q3} q0:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)
    case nanobend.VInj{q1, q2, q3} q0:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)
    case nanobend.VRow{q1, q2, q3} q0:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)
    case nanobend.VFar{q1, q2} q0:
      S.val_signs_row.own(nanobend.Val.core(v), v, n, bits, f, o, h1, mo)

# A run with no steps left stops where it is.
def Run.zero(s: nanobend.Step, ks: List<&2, nanobend.Wait>) -> {nanobend.Term.run(0n, s, ks) == nanobend.Tired{s, ks} : nanobend.Ran}:
  match s ks:
    case nanobend.Need{at, t, q, w} ks:
      {==}
    case nanobend.Walk{t, f, d, o, nanobend.Cold{why}} ks:
      {==}
    case nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} ks:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Nil{}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr{w1, w2, w3}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr2{w1, w2}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup{w1, w2}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup2{w1}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand{w1, w2, w3}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand2{w1}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRow{w1, w2}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WWrap{w1, w2}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WCall{w1, w2, w3, w4}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRet{}, ks}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WBack{w1}, ks}:
      {==}
    case nanobend.Walk{nanobend.Lam{+at, +x, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Uni{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Get{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Mat{+at, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Bod{+at, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Cal{+at, +x, +a, +b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Var{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.One{+q1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Inj{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Tup{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Num{+q1, +q2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Opr{+q1, +q2, +q3, +q4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Walk{nanobend.Sig{+q1, +q2, +q3, +q4, +q5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Sig{+at, +k, +bits, +core, +inj}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Tup{+at, +a, +b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Tup{+at, +a, +b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Opr{+at, +x, +a, +b}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Cal{+at, +x, +a, +b}, +n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Non{}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Var{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.One{+q1}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Inj{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Num{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Lam{+q1, +q2, +q3, +q4}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Uni{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Get{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Mat{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Eval{nanobend.Bod{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{+x, +a}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{+a}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, +t, +info, +d}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, ks}:
      {==}
    case nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{+caller}, ks}:
      {==}

# A run stopped at s (out of steps) and b: if s is not cold, b stopped at s with
# m more; else b stopped too, somewhere.
def R.tired(h: nanobend.Heat, -s: nanobend.Step, -ks: List<&2, nanobend.Wait>, b: nanobend.Ran, +m: Nat) -> Type:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {b == nanobend.Tired{laws.Step.more(s, m), ks} : nanobend.Ran}
    case nanobend.Cold{why}:
      &s2: nanobend.Step -> {b == nanobend.Tired{s2, ks} : nanobend.Ran}

# Two ends of runs: the second the first with m more, unless the first failed
# or stopped cold.
def R.own(+a: nanobend.Ran, b: nanobend.Ran, +m: Nat) -> Type:
  match a:
    case nanobend.End{why}:
      {b == b : nanobend.Ran}
    case nanobend.Has{v, h}:
      {b == nanobend.Has{v, laws.Heat.more(h, m)} : nanobend.Ran}
    case nanobend.Tired{s, ks}:
      R.tired(S.heat(s), s, ks, b, m)
    case nanobend.Miss{at, t, s, ks, mg, mf}:
      {b == nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf} : nanobend.Ran}

# Run from s1 and from s2 (s1 with m more): each step's helper keeps them so
# (the .own lemmas above), until s1 is cold.
def Run.own(
  +gas: Nat, s1: nanobend.Step, ks: List<&2, nanobend.Wait>, +s2: nanobend.Step, +m: Nat, hs: S.own(s1, s2, m)
) -> R.own(nanobend.Term.run(gas, s1, ks), nanobend.Term.run(gas, s2, ks), m):
  match gas s1 ks:
    case 0n nanobend.Need{+at, +t, +q, +w} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Need{at, t, q, w}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Need{at, t, q, w}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 1n+g nanobend.Need{+at, +t, +q, +w} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Need{at, t, q, w}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Need{at, t, q, w}, ks), nanobend.Term.run(1n+g, _, ks), m)
      {==}
    case 0n nanobend.Walk{t, f, d, o, nanobend.Cold{why}} ks:
      (s2, Run.zero(s2, ks))
    case 0n nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} ks:
      (s2, Run.zero(s2, ks))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Nil{}:
      (s2, Run.zero(s2, ks))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr{w1, w2, w3}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WOpr{w1, w2, w3}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr2{w1, w2}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WOpr2{w1, w2}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup{w1, w2}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WTup{w1, w2}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup2{w1}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WTup2{w1}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand{w1, w2, w3}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WHand{w1, w2, w3}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand2{w1}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WHand2{w1}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRow{w1, w2}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WRow{w1, w2}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WWrap{w1, w2}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WWrap{w1, w2}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WCall{w1, w2, w3, w4}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WCall{w1, w2, w3, w4}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRet{}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WRet{}, ks}))
    case 0n nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WBack{w1}, ks}:
      (s2, Run.zero(s2, Con{nanobend.WBack{w1}, ks}))
    case 0n nanobend.Walk{nanobend.Lam{+at, +x, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Uni{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Get{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Get{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Get{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Mat{+at, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Mat{at, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Mat{at, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Bod{+at, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Bod{at, drop, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Bod{at, drop, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Cal{+at, +x, +a, +b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Cal{at, x, a, b}, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Cal{at, x, a, b}, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Non{}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Non{}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Var{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Var{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Var{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.One{+q1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.One{q1}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.One{q1}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Inj{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Inj{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Inj{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Tup{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Tup{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Tup{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Num{+q1, +q2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Num{q1, q2}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Num{q1, q2}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Opr{+q1, +q2, +q3, +q4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Opr{q1, q2, q3, q4}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Opr{q1, q2, q3, q4}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Walk{nanobend.Sig{+q1, +q2, +q3, +q4, +q5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Sig{q1, q2, q3, q4, q5}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Walk{nanobend.Sig{q1, q2, q3, q4, q5}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Sig{+at, +k, +bits, +core, +inj}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Sig{at, k, bits, core, inj}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Sig{at, k, bits, core, inj}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Tup{+at, +a, +b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Tup{at, a, b}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Tup{at, a, b}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Tup{+at, +a, +b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Tup{at, a, b}, 1n+r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Tup{at, a, b}, 1n+r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Opr{+at, +x, +a, +b}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Opr{at, x, a, b}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Opr{at, x, a, b}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Cal{+at, +x, +a, +b}, +n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Cal{at, x, a, b}, n, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Cal{at, x, a, b}, n, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Non{}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Var{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.One{+q1}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Inj{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Num{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Lam{+q1, +q2, +q3, +q4}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Uni{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Get{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Mat{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Eval{nanobend.Bod{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(0n, _, ks), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Nil{}), nanobend.Term.run(0n, _, Nil{}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr{x, b, d}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WOpr{x, b, d}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{+x, +a}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr2{x, a}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WOpr2{x, a}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup{b, d}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WTup{b, d}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup2{a}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WTup2{a}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand{b, r, d}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WHand{b, r, d}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{+a}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand2{a}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WHand2{a}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRow{n, bits}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WRow{n, bits}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WWrap{n, bits}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WWrap{n, bits}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, +t, +info, +d}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WCall{last, t, info, d}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WCall{last, t, info, d}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRet{}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WRet{}, ks}), m)
      {==}
    case 0n nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{+caller}, ks}:
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(0n, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WBack{caller}, ks}), nanobend.Term.run(0n, _, Con{nanobend.WBack{caller}, ks}), m)
      {==}
    case 1n+g nanobend.Walk{t, f, d, o, nanobend.Cold{why}} ks:
      {==}
    case 1n+g nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} ks:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Nil{}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr{w1, w2, w3}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WOpr2{w1, w2}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup{w1, w2}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WTup2{w1}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand{w1, w2, w3}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WHand2{w1}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRow{w1, w2}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WWrap{w1, w2}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WCall{w1, w2, w3, w4}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WRet{}, ks}:
      {==}
    case 1n+g nanobend.Give{v, f, o, nanobend.Cold{why}} Con{nanobend.WBack{w1}, ks}:
      {==}
    case 1n+g nanobend.Walk{nanobend.Lam{+at, +x, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Lam{at, x, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, h}, ks, nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, hm}, m, W.lift(a, nanobend.Frame.bind(f, b), d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Uni{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Uni{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Walk{a, nanobend.Frame.pop(f), d, o, h}, ks, nanobend.Walk{a, nanobend.Frame.pop(f), d, o, hm}, m, W.lift(a, nanobend.Frame.pop(f), d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Get{+at, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Get{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Get{at, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Get.step(at, a, f, d, o, h), ks, nanobend.Get.step(at, a, f, d, o, hm), m, S.get_step.own(at, a, f, d, o, h, m))
    case 1n+g nanobend.Walk{nanobend.Mat{+at, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Mat{at, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Mat{at, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Mat.step(at, a, b, f, d, o, h), ks, nanobend.Mat.step(at, a, b, f, d, o, hm), m, S.mat_step.own(at, a, b, f, d, o, h, m))
    case 1n+g nanobend.Walk{nanobend.Bod{+at, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Bod{at, drop, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Bod{at, drop, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Body.erase(g, drop, {nanobend.Dropped{f, Nil{}, o} : nanobend.Dropped}, a, d, h), ks, nanobend.Body.erase(g, drop, {nanobend.Dropped{f, Nil{}, o} : nanobend.Dropped}, a, d, hm), m, S.body_erase.own(g, drop, {nanobend.Dropped{f, Nil{}, o} : nanobend.Dropped}, a, d, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Cal{+at, +x, +a, +b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Cal{at, x, a, b}, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Cal{at, x, a, b}, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, h), Con{{nanobend.WCall{True{}, Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(nanobend.Info.fun(info, x))), nanobend.Info.call(info, nanobend.Info.fun(info, x)), d} : nanobend.Wait}, ks}, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, hm), m, S.eval_step.own(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Non{}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Non{}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Non{} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Non{} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Non{} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Var{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Var{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Var{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Var{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Var{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Var{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.One{+q1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.One{q1}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.One{q1}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.One{q1} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.One{q1} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.One{q1} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Inj{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Inj{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Inj{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Inj{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Inj{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Inj{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Tup{+q1, +q2, +q3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Tup{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Tup{q1, q2, q3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Tup{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Tup{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Tup{q1, q2, q3} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Num{+q1, +q2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Num{q1, q2}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Num{q1, q2}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Num{q1, q2} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Num{q1, q2} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Num{q1, q2} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Opr{+q1, +q2, +q3, +q4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Opr{q1, q2, q3, q4}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Opr{q1, q2, q3, q4}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Opr{q1, q2, q3, q4} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Opr{q1, q2, q3, q4} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Opr{q1, q2, q3, q4} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Walk{nanobend.Sig{+q1, +q2, +q3, +q4, +q5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Walk{nanobend.Sig{q1, q2, q3, q4, q5}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Sig{q1, q2, q3, q4, q5}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step({nanobend.Sig{q1, q2, q3, q4, q5} : nanobend.Term}, 0n, f, d, o, h), Con{nanobend.WRet{}, ks}, nanobend.Eval.step({nanobend.Sig{q1, q2, q3, q4, q5} : nanobend.Term}, 0n, f, d, o, hm), m, S.eval_step.own({nanobend.Sig{q1, q2, q3, q4, q5} : nanobend.Term}, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Sig{+at, +k, +bits, +core, +inj}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Sig{at, k, bits, core, inj}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Sig{at, k, bits, core, inj}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(core, 0n, f, d, o, h), Con{Bool.pick(nanobend.Wait, nanobend.Term.is_born(core), nanobend.WWrap{k, bits}, nanobend.WRow{k, bits}), ks}, nanobend.Eval.step(core, 0n, f, d, o, hm), m, S.eval_step.own(core, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Tup{+at, +a, +b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Tup{at, a, b}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Tup{at, a, b}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(a, 0n, f, d, o, h), Con{nanobend.WTup{b, d}, ks}, nanobend.Eval.step(a, 0n, f, d, o, hm), m, S.eval_step.own(a, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Tup{+at, +a, +b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Tup{at, a, b}, 1n+r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Tup{at, a, b}, 1n+r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), h), Con{nanobend.WHand{b, r, d}, ks}, nanobend.Eval.step(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), hm), m, S.eval_step.own(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Opr{+at, +x, +a, +b}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Opr{at, x, a, b}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Opr{at, x, a, b}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(a, 0n, f, d, o, h), Con{nanobend.WOpr{x, b, d}, ks}, nanobend.Eval.step(a, 0n, f, d, o, hm), m, S.eval_step.own(a, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Cal{+at, +x, +a, +b}, +n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Cal{at, x, a, b}, n, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Cal{at, x, a, b}, n, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, h), Con{{nanobend.WCall{False{}, Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(nanobend.Info.fun(info, x))), nanobend.Info.call(info, nanobend.Info.fun(info, x)), Nat.add(d, nanobend.Info.weight(info))} : nanobend.Wait}, ks}, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, hm), m, S.eval_step.own(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), {nanobend.Frame{info, vars, size, todo} : nanobend.Frame}, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Non{}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Var{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Var{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.One{+q1}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.One{q1}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Inj{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Inj{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Num{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Num{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Lam{+q1, +q2, +q3, +q4}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Lam{q1, q2, q3, q4}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Uni{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Uni{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Get{+q1, +q2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Get{q1, q2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Mat{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Mat{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Eval{nanobend.Bod{+q1, +q2, +q3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} ks:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Eval{nanobend.Bod{q1, q2, q3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+g, _, ks), m)
      Run.own(g, nanobend.Give{nanobend.VOne{}, f, o, h}, ks, nanobend.Give{nanobend.VOne{}, f, o, hm}, m, G.lift(nanobend.VOne{}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Nil{}), nanobend.Term.run(1n+g, _, Nil{}), m)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr{x, b, d}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WOpr{x, b, d}, ks}), m)
      Run.own(g, nanobend.Eval.step(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), h), Con{nanobend.WOpr2{x, v}, ks}, nanobend.Eval.step(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), hm), m, S.eval_step.own(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{+x, +a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr2{x, a}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WOpr2{x, a}, ks}), m)
      Run.own(g, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, h}, ks, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, hm}, m, G.lift(nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup{b, d}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WTup{b, d}, ks}), m)
      Run.own(g, nanobend.Eval.step(b, 0n, f, d, o, h), Con{nanobend.WTup2{v}, ks}, nanobend.Eval.step(b, 0n, f, d, o, hm), m, S.eval_step.own(b, 0n, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup2{a}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WTup2{a}, ks}), m)
      Run.own(g, nanobend.Val.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), h), ks, nanobend.Val.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), hm), m, S.val_tup.own(a, v, f, Nat.add(o, nanobend.W_STEP()), h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand{b, r, d}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WHand{b, r, d}, ks}), m)
      Run.own(g, nanobend.Eval.step(b, r, f, d, o, h), Con{nanobend.WHand2{v}, ks}, nanobend.Eval.step(b, r, f, d, o, hm), m, S.eval_step.own(b, r, f, d, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{+a}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand2{a}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WHand2{a}, ks}), m)
      Run.own(g, nanobend.Give{nanobend.VTup{nanobend.CBare{}, a, v}, f, o, h}, ks, nanobend.Give{nanobend.VTup{nanobend.CBare{}, a, v}, f, o, hm}, m, G.lift(nanobend.VTup{nanobend.CBare{}, a, v}, f, o, h, hm, m, H.refl(h, m)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRow{n, bits}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WRow{n, bits}, ks}), m)
      Run.own(g, nanobend.Val.signs(v, n, bits, f, o, h), ks, nanobend.Val.signs(v, n, bits, f, o, hm), m, S.val_signs.own(v, n, bits, f, o, h, m))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WWrap{n, bits}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WWrap{n, bits}, ks}), m)
      Run.own(g, nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, h}, bits, f, o), ks, nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, hm}, bits, f, o), m, S.val_wrap.own(64n, n, nanobend.CHAIN(), nanobend.Signed{v, h}, nanobend.Signed{v, hm}, bits, f, o, m, Sg.lift(v, h, hm, m, H.refl(h, m))))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, +t, +info, +d}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WCall{last, t, info, d}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WCall{last, t, info, d}, ks}), m)
      Run.own(g, nanobend.Walk{t, {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})} : nanobend.Frame}, d, 0n, nanobend.Heat.call(last, h, o, d)}, nanobend.Wait.back(last, f, ks), nanobend.Walk{t, {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})} : nanobend.Frame}, d, 0n, nanobend.Heat.call(last, hm, o, d)}, m, W.lift(t, {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})} : nanobend.Frame}, d, 0n, nanobend.Heat.call(last, h, o, d), nanobend.Heat.call(last, hm, o, d), m, H.call.own(last, h, hm, o, d, m, H.refl(h, m))))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRet{}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WRet{}, ks}), m)
      Run.own(g, nanobend.Give{v, f, 0n, nanobend.Heat.pay(h, o)}, ks, nanobend.Give{v, f, 0n, nanobend.Heat.pay(hm, o)}, m, G.lift(v, f, 0n, nanobend.Heat.pay(h, o), nanobend.Heat.pay(hm, o), m, H.pay.own(h, hm, o, m, H.refl(h, m))))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{+caller}, ks}:
      +h = {nanobend.Heat{h1, h2, h3, h4, h5, h6, h7} : nanobend.Heat}
      +hm = laws.Heat.more(h, m)
      %Equal.flip(nanobend.Step, s2, laws.Step.more(nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, m), hs) :
        R.own(nanobend.Term.run(1n+g, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WBack{caller}, ks}), nanobend.Term.run(1n+g, _, Con{nanobend.WBack{caller}, ks}), m)
      Run.own(g, nanobend.Give{v, caller, o, h}, ks, nanobend.Give{v, caller, o, hm}, m, G.lift(v, caller, o, h, hm, m, H.refl(h, m)))

def S.own.refl(+s: nanobend.Step, +m: Nat) -> S.own(s, laws.Step.more(s, m), m):
  match s:
    case nanobend.Need{at, t, q, w}:
      {==}
    case nanobend.Walk{t, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}:
      {==}
    case nanobend.Walk{t, f, d, o, nanobend.Cold{why}}:
      {==}
    case nanobend.Eval{t, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}:
      {==}
    case nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}:
      {==}
    case nanobend.Give{v, f, o, nanobend.Cold{why}}:
      {==}

def Rounds.own(+far: Nat, r1: nanobend.Ran, -r2: nanobend.Ran, +m: Nat, h: R.own(r1, r2, m)) ->
  R.own(nanobend.Fun.run(far, r1), nanobend.Fun.run(far, r2), m):
  match far r1:
    case 1n+g nanobend.Tired{nanobend.Need{+at, +t, +q, +w}, +ks}:
      +s = {nanobend.Need{at, t, q, w} : nanobend.Step}
      %Equal.flip(nanobend.Ran, r2, nanobend.Tired{laws.Step.more(s, m), ks}, h) :
        R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
      +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
      +t2 = nanobend.Term.run(nanobend.GAS(), laws.Step.more(s, m), ks)
      Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, laws.Step.more(s, m), m, S.own.refl(s, m)))
    case 1n+g nanobend.Tired{nanobend.Walk{+t, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}}, +ks}:
      +s = {nanobend.Walk{t, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}} : nanobend.Step}
      %Equal.flip(nanobend.Ran, r2, nanobend.Tired{laws.Step.more(s, m), ks}, h) :
        R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
      +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
      +t2 = nanobend.Term.run(nanobend.GAS(), laws.Step.more(s, m), ks)
      Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, laws.Step.more(s, m), m, S.own.refl(s, m)))
    case 1n+g nanobend.Tired{nanobend.Walk{+t, +f, +d, +o, nanobend.Cold{+why}}, +ks}:
      match h:
        case (+s2, e):
          +s = {nanobend.Walk{t, f, d, o, nanobend.Cold{why}} : nanobend.Step}
          %Equal.flip(nanobend.Ran, r2, nanobend.Tired{s2, ks}, e) :
            R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
          +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
          +t2 = nanobend.Term.run(nanobend.GAS(), s2, ks)
          Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, s2, m, {==}))
    case 1n+g nanobend.Tired{nanobend.Eval{+t, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}}, +ks}:
      +s = {nanobend.Eval{t, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}} : nanobend.Step}
      %Equal.flip(nanobend.Ran, r2, nanobend.Tired{laws.Step.more(s, m), ks}, h) :
        R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
      +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
      +t2 = nanobend.Term.run(nanobend.GAS(), laws.Step.more(s, m), ks)
      Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, laws.Step.more(s, m), m, S.own.refl(s, m)))
    case 1n+g nanobend.Tired{nanobend.Eval{+t, +n, +f, +d, +o, nanobend.Cold{+why}}, +ks}:
      match h:
        case (+s2, e):
          +s = {nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}} : nanobend.Step}
          %Equal.flip(nanobend.Ran, r2, nanobend.Tired{s2, ks}, e) :
            R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
          +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
          +t2 = nanobend.Term.run(nanobend.GAS(), s2, ks)
          Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, s2, m, {==}))
    case 1n+g nanobend.Tired{nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}}, +ks}:
      +s = {nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}} : nanobend.Step}
      %Equal.flip(nanobend.Ran, r2, nanobend.Tired{laws.Step.more(s, m), ks}, h) :
        R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
      +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
      +t2 = nanobend.Term.run(nanobend.GAS(), laws.Step.more(s, m), ks)
      Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, laws.Step.more(s, m), m, S.own.refl(s, m)))
    case 1n+g nanobend.Tired{nanobend.Give{+v, +f, +o, nanobend.Cold{+why}}, +ks}:
      match h:
        case (+s2, e):
          +s = {nanobend.Give{v, f, o, nanobend.Cold{why}} : nanobend.Step}
          %Equal.flip(nanobend.Ran, r2, nanobend.Tired{s2, ks}, e) :
            R.own(nanobend.Fun.run(1n+g, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+g, _), m)
          +t1 = nanobend.Term.run(nanobend.GAS(), s, ks)
          +t2 = nanobend.Term.run(nanobend.GAS(), s2, ks)
          Rounds.own(g, t1, t2, m, Run.own(nanobend.GAS(), s, ks, s2, m, {==}))
    case 0n nanobend.Tired{+s, +ks}:
      h
    case far nanobend.End{why}:
      {==}
    case far nanobend.Has{v, heat}:
      %Equal.flip(nanobend.Ran, r2, nanobend.Has{v, laws.Heat.more(heat, m)}, h) :
        R.own(nanobend.Fun.run(far, nanobend.Has{v, heat}), nanobend.Fun.run(far, _), m)
      {==}
    case far nanobend.Miss{+at, +t, +s, +ks, +mg, +mf}:
      %Equal.flip(nanobend.Ran, r2, nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}, h) :
        R.own(nanobend.Fun.run(far, nanobend.Miss{at, t, s, ks, mg, mf}), nanobend.Fun.run(far, _), m)
      {==}

# What Fun.call.end says of the two ends: if the first is Done, so is the
# second, with the same value and m more.
def End.own(
  r1: nanobend.Ran, -r2: nanobend.Ran, -gave: nanobend.Val, -last: nanobend.Heat, +m: Nat, h: R.own(r1, r2, m),
  e: {nanobend.Fun.call.end(r1) == Done{nanobend.Run{gave, last}} : laws.Ran()}
) -> {nanobend.Fun.call.end(r2) == Done{nanobend.Run{gave, laws.Heat.more(last, m)}} : laws.Ran()}:
  match r1:
    case nanobend.End{+why}:
      -G = {nanobend.Fun.call.end(r2) == Done{nanobend.Run{gave, laws.Heat.more(last, m)}} : laws.Ran()}
      Empty.absurd(G, Result.clash(&2, &2, nanobend.Ran, nanobend.Run, nanobend.End{why}, nanobend.Run{gave, last}, e))
    case nanobend.Has{+v, +heat}:
      %Equal.flip(nanobend.Ran, r2, nanobend.Has{v, laws.Heat.more(heat, m)}, h) :
        {nanobend.Fun.call.end(_) == Done{nanobend.Run{gave, laws.Heat.more(last, m)}} : laws.Ran()}
      -a = {Done{nanobend.Run{nanobend.Val.flat(v), heat}} : laws.Ran()}
      -b = {Done{nanobend.Run{gave, last}} : laws.Ran()}
      Equal.cong(laws.Ran(), laws.Ran(), x => laws.Res.more(x, m), a, b, e)
    case nanobend.Tired{s, ks}:
      -G = {nanobend.Fun.call.end(r2) == Done{nanobend.Run{gave, laws.Heat.more(last, m)}} : laws.Ran()}
      Empty.absurd(G, Result.clash(&2, &2, nanobend.Ran, nanobend.Run, nanobend.End{"out of work"}, nanobend.Run{gave, last}, e))
    case nanobend.Miss{+at, +t, +s, +ks, +mg, +mf}:
      -G = {nanobend.Fun.call.end(r2) == Done{nanobend.Run{gave, laws.Heat.more(last, m)}} : laws.Ran()}
      Empty.absurd(G, Result.clash(&2, &2, nanobend.Ran, nanobend.Run, nanobend.Miss{at, t, s, ks, mg, mf}, nanobend.Run{gave, last}, e))

# A run's failure (End) is no stop for a far cell.
def Miss.clash(
  -why: String, -at: Nat, -t: U32, -s: nanobend.Step, -ks: List<&2, nanobend.Wait>, -mg: Nat, -mf: Nat,
  e: {Fail{nanobend.End{why}} == Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : laws.Ran()}
) -> Empty:
  %Equal.flip(laws.Ran(), Fail{nanobend.End{why}}, Fail{nanobend.Miss{at, t, s, ks, mg, mf}}, e) : laws.Res.goes(_)
  Unit{}

# What Fun.call.end says of the two ends: if the first stopped for a far
# cell, so did the second, at the same cell, its step with m more.
def End.miss(
  r1: nanobend.Ran, -r2: nanobend.Ran, -at: Nat, -t: U32, -s: nanobend.Step, -ks: List<&2, nanobend.Wait>, -mg: Nat, -mf: Nat, +m: Nat,
  h: R.own(r1, r2, m),
  e: {nanobend.Fun.call.end(r1) == Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : laws.Ran()}
) -> {nanobend.Fun.call.end(r2) == Fail{nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}} : laws.Ran()}:
  match r1:
    case nanobend.End{+why}:
      -G = {nanobend.Fun.call.end(r2) == Fail{nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}} : laws.Ran()}
      Empty.absurd(G, Miss.clash(why, at, t, s, ks, mg, mf, e))
    case nanobend.Has{+v, +heat}:
      -G = {nanobend.Fun.call.end(r2) == Fail{nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}} : laws.Ran()}
      -a = {Done{nanobend.Run{nanobend.Val.flat(v), heat}} : laws.Ran()}
      -b = {Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : laws.Ran()}
      Empty.absurd(G, Result.clash(&2, &2, nanobend.Ran, nanobend.Run, nanobend.Miss{at, t, s, ks, mg, mf}, nanobend.Run{nanobend.Val.flat(v), heat}, Equal.flip(laws.Ran(), a, b, e)))
    case nanobend.Tired{q, qs}:
      -G = {nanobend.Fun.call.end(r2) == Fail{nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}} : laws.Ran()}
      Empty.absurd(G, Miss.clash("out of work", at, t, s, ks, mg, mf, e))
    case nanobend.Miss{+at1, +t1, +s1, +ks1, +mg1, +mf1}:
      %Equal.flip(nanobend.Ran, r2, nanobend.Miss{at1, t1, laws.Step.more(s1, m), ks1, mg1, mf1}, h) :
        {nanobend.Fun.call.end(_) == Fail{nanobend.Miss{at, t, laws.Step.more(s, m), ks, mg, mf}} : laws.Ran()}
      -a = {Fail{nanobend.Miss{at1, t1, s1, ks1, mg1, mf1}} : laws.Ran()}
      -b = {Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : laws.Ran()}
      Equal.cong(laws.Ran(), laws.Ran(), x => laws.Res.more(x, m), a, b, e)

# What Fun.call.end says of the two ends, for any end r of the first that
# is not a failure: the second ends with r, m more.
def End.go(r1: nanobend.Ran, -r2: nanobend.Ran, r: laws.Ran(), +m: Nat, h: R.own(r1, r2, m)) -> (
  {nanobend.Fun.call.end(r1) == r : laws.Ran()} -> laws.Res.goes(r) -> {nanobend.Fun.call.end(r2) == laws.Res.more(r, m) : laws.Ran()}
):
  match r:
    case Done{nanobend.Run{+gave, +last}}:
      e => g => End.own(r1, r2, gave, last, m, h, e)
    case Fail{nanobend.Miss{+at, +t, +s, +ks, +mg, +mf}}:
      e => g => End.miss(r1, r2, at, t, s, ks, mg, mf, m, h, e)
    case Fail{nanobend.End{why}}:
      e => g => Empty.absurd({nanobend.Fun.call.end(r2) == laws.Res.more(Fail{nanobend.End{why}}, m) : laws.Ran()}, g)
    case Fail{nanobend.Has{v, heat}}:
      e => g => Empty.absurd({nanobend.Fun.call.end(r2) == laws.Res.more(Fail{nanobend.Has{v, heat}}, m) : laws.Ran()}, g)
    case Fail{nanobend.Tired{q, qs}}:
      e => g => Empty.absurd({nanobend.Fun.call.end(r2) == laws.Res.more(Fail{nanobend.Tired{q, qs}}, m) : laws.Ran()}, g)

# A far value read into a step with m more: that step with the value, m more.
def Fill.more(+s: nanobend.Step, -v: nanobend.Val, +m: Nat) ->
  {nanobend.Step.fill(laws.Step.more(s, m), v) == laws.Step.more(nanobend.Step.fill(s, v), m) : nanobend.Step}:
  match s:
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VTup{c, x, rest}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VNum{q1}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, o, h}:
      {==}
    case nanobend.Eval{t, n, f, d, o, h}:
      {==}
    case nanobend.Give{x, f, o, h}:
      {==}
    case nanobend.Need{at, t, q, w}:
      {==}

def S.fill_own(+s: nanobend.Step, +v: nanobend.Val, +m: Nat) ->
  S.own(nanobend.Step.fill(s, v), nanobend.Step.fill(laws.Step.more(s, m), v), m):
  -a = nanobend.Step.fill(laws.Step.more(s, m), v)
  -b = laws.Step.more(nanobend.Step.fill(s, v), m)
  %Equal.flip(nanobend.Step, a, b, Fill.more(s, v, m)) : S.own(nanobend.Step.fill(s, v), _, m)
  S.own.refl(nanobend.Step.fill(s, v), m)

def laws.work_own(f, arg, heat, more, at, t, s, ks, mg, mf, v, r, q):
  match f:
    case nanobend.Fun{+name, +a, +r0, +tree, +form, +book, +entry}:
      +f = {nanobend.Fun{name, a, r0, tree, form, book, entry} : nanobend.Fun}
      info = {nanobend.Info{nanobend.Fun.name(f), nanobend.Fun.home(f, word.Tip{}), nanobend.Fun.size(f)} : nanobend.Info}
      +home = {nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(arg, nanobend.VOne{})} : nanobend.Frame}
      +h1 = nanobend.Heat.run(heat)
      +h2 = nanobend.Heat.run(laws.Heat.more(heat, more))
      +t0 = nanobend.Fun.tree(f)
      +s1 = {nanobend.Walk{t0, home, 0n, 0n, h1} : nanobend.Step}
      +s2 = {nanobend.Walk{t0, home, 0n, 0n, h2} : nanobend.Step}
      +first1 = nanobend.Term.run(nanobend.GAS(), s1, Nil{})
      +first2 = nanobend.Term.run(nanobend.GAS(), s2, Nil{})
      hs = W.lift(t0, home, 0n, 0n, h1, h2, more, H.run.own(heat, more))
      hr = Run.own(nanobend.GAS(), s1, Nil{}, s2, more, hs)
      +far1 = nanobend.Fun.run(nanobend.FAR(), first1)
      +far2 = nanobend.Fun.run(nanobend.FAR(), first2)
      hf = Rounds.own(nanobend.FAR(), first1, first2, more, hr)
      +q1 = nanobend.Step.fill(s, v)
      +q2 = nanobend.Step.fill(laws.Step.more(s, more), v)
      +w1 = nanobend.Term.run(mg, q1, ks)
      +w2 = nanobend.Term.run(mg, q2, ks)
      hw = Rounds.own(mf, w1, w2, more, Run.own(mg, q1, ks, q2, more, S.fill_own(s, v, more)))
      (End.go(far1, far2, r, more, hf), End.go(nanobend.Fun.run(mf, w1), nanobend.Fun.run(mf, w2), q, more, hw))


# tx_coin
# -------
#
# The map keyed by its addresses' keys. K turns each leaf's address into its
# key (Hash.key); the walks go by keys alone, so on K's tree the client's set
# is the set by address of a map whose addresses are the keys (O.State.set,
# the client's map before the keys): what is proved of that one holds here.

def O.Tree.set.end(
  whole: state.Tree, +split: Nat, +addr: hash.Hash, body: state.Entry, same: Bool
) -> state.Tree:
  match whole same:
    case state.Leaf{kept, a, b} True{}:
      state.Leaf{state.New{}, a, body}
    case whole same:
      side = hash.Hash.bit(addr, split)
      state.Tree.set.new(whole, split, state.Leaf{state.New{}, addr, body}, side)

def O.Tree.set.if(
  kept: state.Age,
  bit: Nat,
  zero: state.Tree,
  one: state.Tree,
  +split: Nat,
  addr: hash.Hash,
  body: state.Entry,
  in_zero: Unit -> state.Tree,
  in_one: Unit -> state.Tree,
  below: Bool,
  side: Bool
) -> state.Tree:
  match below side:
    case True{} True{}:
      state.Node{state.New{}, bit, zero, in_one(Unit{})}
    case True{} False{}:
      state.Node{state.New{}, bit, in_zero(Unit{}), one}
    case False{} _:
      same = Nat.is_eq(split, 256n)
      O.Tree.set.end(state.Node{kept, bit, zero, one}, split, addr, body, same)

def O.Tree.set(tree: state.Tree, +split: Nat, +addr: hash.Hash, +body: state.Entry) ->
  state.Tree:
  match tree:
    case state.Void{}:
      state.Leaf{state.New{}, addr, body}
    case state.Leaf{kept, a, b}:
      same = Nat.is_eq(split, 256n)
      O.Tree.set.end(state.Leaf{kept, a, b}, split, addr, body, same)
    case state.Far{at}:
      state.Leaf{state.New{}, addr, body}
    case state.Node{kept, +bit, +zero, +one}:
      O.Tree.set.if(
        kept,
        bit,
        zero,
        one,
        split,
        addr,
        body,
        u => O.Tree.set(zero, split, addr, body),
        u => O.Tree.set(one, split, addr, body),
        Nat.is_lt(bit, split),
        hash.Hash.bit(addr, bit)
      )

def O.Tree.get(tree: state.Tree, +addr: hash.Hash) -> Maybe<&2, state.Entry>:
  state.Tree.get.go(state.Tree.near(tree, addr), addr)

def O.State.get(root: state.Tree, addr: hash.Hash) -> Maybe<&2, state.Entry>:
  O.Tree.get(root, addr)

def O.State.set.go(near: state.Tree, addr: hash.Hash) -> Nat:
  match near:
    case state.Leaf{kept, a, b}:
      state.Hash.split(a, addr)
    case _:
      256n

def O.State.set(+root: state.Tree, +addr: hash.Hash, e: state.Entry) -> state.Tree:
  split = O.State.set.go(state.Tree.near(root, addr), addr)
  O.Tree.set(root, split, addr, e)

# No Bool is its own turning.
def Bool.not.clash(b: Bool, e: {Bool.not(b) == b : Bool}) -> Empty:
  match b:
    case True{}:
      Bool.clash(e)
    case False{}:
      Bool.differ(e)

# a is under b.
def Nat.below(a: Nat, b: Nat) -> Data:
  {True{} == Nat.is_lt(a, b) : Bool}

# No comparison says both less and equal.
def Cmp.lt.clash(
  c: Cmp,
  l: {True{} == Cmp.is_lt(c) : Bool},
  e: {True{} == Cmp.is_eq(c) : Bool}
) -> Empty:
  match c:
    case LT{}:
      Bool.differ(e)
    case EQ{}:
      Bool.differ(l)
    case GT{}:
      Bool.differ(l)

# No number is said not to equal itself.
def Nat.eq.self(a: Nat, e: {False{} == Nat.is_eq(a, a) : Bool}) -> Empty:
  match a:
    case 0n:
      Bool.clash(e)
    case 1n+p:
      Nat.eq.self(p, e)

# Nor are two numbers that are one.
def Nat.eq.clash(a: Nat, -b: Nat, same: {a == b : Nat}) ->
  ({False{} == Nat.is_eq(a, b) : Bool} -> Empty):
  %same : ({False{} == Nat.is_eq(a, _) : Bool} -> Empty)
  e => Nat.eq.self(a, e)

# No number is under itself.
def Nat.below.self(n: Nat) -> {False{} == Nat.is_lt(n, n) : Bool}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      Nat.below.self(p)

# What is under n is under all that is not under n.
def Nat.below.past(
  i: Nat,
  n: Nat,
  s: Nat,
  h: Nat.below(i, n),
  g: {False{} == Nat.is_lt(s, n) : Bool}
) -> Nat.below(i, s):
  match i n s:
    case 0n 0n s:
      Empty.absurd(Nat.below(0n, s), Bool.differ(h))
    case 1n+p 0n s:
      Empty.absurd(Nat.below(1n+p, s), Bool.differ(h))
    case i 1n+q 0n:
      Empty.absurd(Nat.below(i, 0n), Bool.clash(g))
    case 0n 1n+q 1n+r:
      {==}
    case 1n+p 1n+q 1n+r:
      Nat.below.past(p, q, r, h, g)

# What is not above a, which is under b, is under b.
def Nat.below.from(
  s: Nat,
  a: Nat,
  b: Nat,
  g: {False{} == Nat.is_lt(a, s) : Bool},
  h: Nat.below(a, b)
) -> Nat.below(s, b):
  match s a b:
    case s 0n 0n:
      Empty.absurd(Nat.below(s, 0n), Bool.differ(h))
    case s 1n+q 0n:
      Empty.absurd(Nat.below(s, 0n), Bool.differ(h))
    case 0n a 1n+r:
      {==}
    case 1n+p 0n 1n+r:
      Empty.absurd(Nat.below(1n+p, 1n+r), Bool.clash(g))
    case 1n+p 1n+q 1n+r:
      Nat.below.from(p, q, r, g, h)

# What a is under is not under a.
def Nat.below.back(a: Nat, b: Nat, h: Nat.below(a, b)) ->
  {False{} == Nat.is_lt(b, a) : Bool}:
  match a b:
    case 0n 0n:
      {==}
    case 0n 1n+q:
      {==}
    case 1n+p 0n:
      Empty.absurd({False{} == True{} : Bool}, Bool.differ(h))
    case 1n+p 1n+q:
      Nat.below.back(p, q, h)

# What is under a, which is under b, is under b.
def Nat.below.trans(
  i: Nat, +a: Nat, +b: Nat, h: Nat.below(i, a), +g: Nat.below(a, b)
) -> Nat.below(i, b):
  Nat.below.past(i, a, b, h, Nat.below.back(a, b, g))

# If a is not under b, a is b or b is under a: what follows from each
# follows.
def Nat.below.not(
  a: Nat,
  b: Nat,
  -R: Type,
  e: {False{} == Nat.is_lt(a, b) : Bool},
  same: {a == b : Nat} -> R,
  less: Nat.below(b, a) -> R
) -> R:
  match a b:
    case 0n 0n:
      same({==})
    case 0n 1n+q:
      Empty.absurd(R, Bool.clash(e))
    case 1n+p 0n:
      less({==})
    case 1n+p 1n+q:
      Nat.below.not(
        p,
        q,
        R,
        e,
        f => same(Equal.cong(Nat, Nat, k => 1n+k, p, q, f)),
        less
      )

# Word
# ----

# a and b differ at their bit i.
def Word.differ(n: Nat, a: Word(n), b: Word(n), i: Nat) -> Data:
  {Bool.not(word.Word.bit(n, b, i)) == word.Word.bit(n, a, i) : Bool}

# What Word.split says of a and b: they are one, and it is n; or it is
# under n, and they differ there. What follows from each follows.
def Word.split.is(
  n: Nat,
  a: Word(n),
  b: Word(n),
  -R: Type,
  same: {word.Word.split(n, a, b) == n : Nat} -> {a == b : Word(n)} -> R,
  differ:
    Nat.below(word.Word.split(n, a, b), n) ->
    Word.differ(n, a, b, word.Word.split(n, a, b)) ->
    R
) -> R:
  match n:
    case 0n:
      match a b:
        case WNil{} WNil{}:
          same({==})({==})
    case 1n+p:
      match a b:
        case WCon{True{}, s} WCon{True{}, t}:
          -i = word.Word.split(p, s, t)
          Word.split.is(
            p,
            s,
            t,
            R,
            e => f => same(Equal.cong(Nat, Nat, k => 1n+k, i, p, e))(
              Equal.cong(Word(p), Word(1n+p), w => WCon{True{}, w}, s, t, f)
            ),
            differ
          )
        case WCon{True{}, s} WCon{False{}, t}:
          differ({==})({==})
        case WCon{False{}, s} WCon{True{}, t}:
          differ({==})({==})
        case WCon{False{}, s} WCon{False{}, t}:
          -i = word.Word.split(p, s, t)
          Word.split.is(
            p,
            s,
            t,
            R,
            e => f => same(Equal.cong(Nat, Nat, k => 1n+k, i, p, e))(
              Equal.cong(Word(p), Word(1n+p), w => WCon{False{}, w}, s, t, f)
            ),
            differ
          )

# Two words have the same bits under their split.
def Word.split.low(
  n: Nat,
  a: Word(n),
  b: Word(n),
  i: Nat,
  h: Nat.below(i, word.Word.split(n, a, b))
) -> {word.Word.bit(n, a, i) == word.Word.bit(n, b, i) : Bool}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a b i:
        case WCon{True{}, s} WCon{True{}, t} 0n:
          {==}
        case WCon{True{}, s} WCon{True{}, t} 1n+j:
          Word.split.low(p, s, t, j, h)
        case WCon{False{}, s} WCon{False{}, t} 0n:
          {==}
        case WCon{False{}, s} WCon{False{}, t} 1n+j:
          Word.split.low(p, s, t, j, h)
        case WCon{True{}, s} WCon{False{}, t} 0n:
          Empty.absurd({True{} == False{} : Bool}, Bool.differ(h))
        case WCon{False{}, s} WCon{True{}, t} 0n:
          Empty.absurd({False{} == True{} : Bool}, Bool.differ(h))
        case WCon{True{}, s} WCon{False{}, t} 1n+j:
          -G = {word.Word.bit(p, s, j) == word.Word.bit(p, t, j) : Bool}
          Empty.absurd(G, Bool.differ(h))
        case WCon{False{}, s} WCon{True{}, t} 1n+j:
          -G = {word.Word.bit(p, s, j) == word.Word.bit(p, t, j) : Bool}
          Empty.absurd(G, Bool.differ(h))

# A word's split with itself is its size.
def Word.split.self(n: Nat, a: Word(n)) ->
  {word.Word.split(n, a, a) == n : Nat}:
  match n:
    case 0n:
      {==}
    case 1n+p:
      match a:
        case WCon{True{}, t}:
          -i = word.Word.split(p, t, t)
          Equal.cong(Nat, Nat, k => 1n+k, i, p, Word.split.self(p, t))
        case WCon{False{}, t}:
          -i = word.Word.split(p, t, t)
          Equal.cong(Nat, Nat, k => 1n+k, i, p, Word.split.self(p, t))

# Two joins that are one have the same first words.
def Word.join.head(
  +n: Nat,
  -m: Nat,
  a: Word(n),
  c: Word(n),
  -b: Word(m),
  -d: Word(m),
  e: {
    word.Word.join(n, m, a, b) == word.Word.join(n, m, c, d)
    : Word(Nat.add(n, m))
  }
) -> {a == c : Word(n)}:
  -W = Word(Nat.add(n, m))
  -x = word.Word.join(n, m, a, b)
  -y = word.Word.join(n, m, c, d)
  %Word.head_join(n, m, a, b) : {_ == c : Word(n)}
  %Word.head_join(n, m, c, d) : {word.Word.head(n, m, x) == _ : Word(n)}
  Equal.cong(W, Word(n), w => word.Word.head(n, m, w), x, y, e)

# And the same second words.
def Word.join.tail(
  +n: Nat,
  -m: Nat,
  a: Word(n),
  c: Word(n),
  -b: Word(m),
  -d: Word(m),
  e: {
    word.Word.join(n, m, a, b) == word.Word.join(n, m, c, d)
    : Word(Nat.add(n, m))
  }
) -> {b == d : Word(m)}:
  -W = Word(Nat.add(n, m))
  -x = word.Word.join(n, m, a, b)
  -y = word.Word.join(n, m, c, d)
  %Word.tail_join(n, m, a, b) : {_ == d : Word(m)}
  %Word.tail_join(n, m, c, d) : {word.Word.tail(n, m, x) == _ : Word(m)}
  Equal.cong(W, Word(m), w => word.Word.tail(n, m, w), x, y, e)

# A number equals itself.
def U64.is_eq.self(x: word.U64) -> {True{} == word.U64.is_eq(x, x) : Bool}:
  match x:
    case word.U64{U32{a}, U32{b}}:
      -i = Cmp.is_eq(Word.cmp(32n, b, b))
      %Word.cmp.self(32n, a) : {True{} == Bool.and(Cmp.is_eq(_), i) : Bool}
      %Word.cmp.self(32n, b) : {True{} == Cmp.is_eq(_) : Bool}
      {==}

# x and y differ at their bit i.
def Hash.differ(x: hash.Hash, y: hash.Hash, i: Nat) -> Data:
  {Bool.not(hash.Hash.bit(y, i)) == hash.Hash.bit(x, i) : Bool}

# Two hashes of the same 256 bits are one.
def Hash.word.same(
  x: hash.Hash,
  y: hash.Hash,
  +e: {hash.Hash.word(x) == hash.Hash.word(y) : Word(256n)}
) -> {x == y : hash.Hash}:
  match x y:
    case hash.Hash{+a, +b, +c, +d} hash.Hash{+f, +g, +h, +i}:
      +wa = word.U64.word(a)
      +wb = word.U64.word(b)
      +wc = word.U64.word(c)
      +wd = word.U64.word(d)
      +wf = word.U64.word(f)
      +wg = word.U64.word(g)
      +wh = word.U64.word(h)
      +wi = word.U64.word(i)
      -j = word.Word.join(64n, 64n, wc, wd)
      -k = word.Word.join(64n, 64n, wh, wi)
      -l = word.Word.join(64n, 128n, wb, j)
      -m = word.Word.join(64n, 128n, wg, k)
      +t = Word.join.tail(64n, 192n, wa, wf, l, m, e)
      +u = Word.join.tail(64n, 128n, wb, wg, j, k, t)
      Hash.same(
        a,
        b,
        c,
        d,
        f,
        g,
        h,
        i,
        U64.word_same(a, f)(Word.join.head(64n, 192n, wa, wf, l, m, e)),
        U64.word_same(b, g)(Word.join.head(64n, 128n, wb, wg, j, k, t)),
        U64.word_same(c, h)(Word.join.head(64n, 64n, wc, wh, wd, wi, u)),
        U64.word_same(d, i)(Word.join.tail(64n, 64n, wc, wh, wd, wi, u))
      )

# A hash is the same as itself.
def Hash.same.self(x: hash.Hash) -> {True{} == hash.Hash.same(x, x) : Bool}:
  match x:
    case hash.Hash{+a, +b, +c, +d}:
      -B = Bool
      -j = word.U64.is_eq(b, b)
      -k = word.U64.is_eq(c, c)
      -l = word.U64.is_eq(d, d)
      %U64.is_eq.self(a) : {
        True{} == Bool.and(Bool.and(_, j), Bool.and(k, l)) : B
      }
      %U64.is_eq.self(b) : {True{} == Bool.and(_, Bool.and(k, l)) : B}
      %U64.is_eq.self(c) : {True{} == Bool.and(_, l) : B}
      U64.is_eq.self(d)

# No two hashes that are one have a bit that is v in one and not in the
# other.
def Hash.same.clash(
  -x: hash.Hash,
  -y: hash.Hash,
  -n: Nat,
  v: Bool,
  same: {x == y : hash.Hash},
  ex: {v == hash.Hash.bit(x, n) : Bool}
) -> ({Bool.not(v) == hash.Hash.bit(y, n) : Bool} -> Empty):
  -B = Bool
  -i = hash.Hash.bit(x, n)
  %same : ({Bool.not(v) == hash.Hash.bit(_, n) : Bool} -> Empty)
  ey => Bool.not.clash(
    v, Equal.trans(B, Bool.not(v), i, v, ey, Equal.sym(B, v, i, ex))
  )

# Two hashes with a bit that is v in one and not in the other are not
# the same.
def Hash.clash(
  +x: hash.Hash,
  +y: hash.Hash,
  -n: Nat,
  v: Bool,
  ex: {v == hash.Hash.bit(x, n) : Bool},
  ey: {Bool.not(v) == hash.Hash.bit(y, n) : Bool}
) -> {False{} == hash.Hash.same(x, y) : Bool}:
  Bool.case(
    hash.Hash.same(x, y),
    c => {False{} == c : Bool},
    e => Empty.absurd(
      {False{} == True{} : Bool},
      Hash.same.clash(x, y, n, v, Hash.same.is(x, y, e), ex)(ey)
    ),
    e => {==}
  )

# If the split of x and y is 256, they are one.
# Hash.split is the split of the two hashes' words.
def Hash.split.word(+x: hash.Hash, +y: hash.Hash) -> {
  word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y)) ==
  state.Hash.split(x, y) : Nat
}:
  -w = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  Bool.case(
    hash.Hash.same(x, y),
    c => {w == state.Hash.split.if(x, y, c) : Nat},
    e =>
      %Hash.same.is(x, y, e) : {
        word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(_)) == 256n :
        Nat
      }
      Word.split.self(256n, hash.Hash.word(x))
    ,
    e => {==}
  )

# What Hash.split is, the split of the two words is.
def Hash.split.old(
  +x: hash.Hash,
  +y: hash.Hash,
  -s: Nat,
  es: {state.Hash.split(x, y) == s : Nat}
) -> {word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y)) == s : Nat}:
  -w = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  Equal.trans(Nat, w, state.Hash.split(x, y), s, Hash.split.word(x, y), es)

def Hash.split.same(
  +x: hash.Hash,
  +y: hash.Hash,
  -s: Nat,
  es: {state.Hash.split(x, y) == s : Nat}
) -> ({True{} == Nat.is_eq(s, 256n) : Bool} -> {x == y : hash.Hash}):
  -G = {x == y : hash.Hash}
  +i = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  %Hash.split.old(x, y, s, es) : (
    {True{} == Nat.is_eq(_, 256n) : Bool} -> {x == y : hash.Hash}
  )
  e => Word.split.is(
    256n,
    hash.Hash.word(x),
    hash.Hash.word(y),
    G,
    f => g => Hash.word.same(x, y, g),
    l => d => Empty.absurd(G, Cmp.lt.clash(Nat.cmp(i, 256n), l, e))
  )

# The i-th bit of the word of a hash written out, its four numbers each
# of two words of 32 bits, is the bit that Hash.bit reads in one of
# those eight words: by cases of the place, each of the 256 by
# computation on the words' bits, and False past the last.
def Hash.bit.is.at(
  a0: Word(32n),
  a1: Word(32n),
  b0: Word(32n),
  b1: Word(32n),
  c0: Word(32n),
  c1: Word(32n),
  d0: Word(32n),
  d1: Word(32n),
  i: Nat
) -> {
  word.Word.bit(256n, hash.Hash.word(hash.Hash{
    word.U64{U32{a0}, U32{a1}},
    word.U64{U32{b0}, U32{b1}},
    word.U64{U32{c0}, U32{c1}},
    word.U64{U32{d0}, U32{d1}}
  }), i)
  == hash.Hash.bit(hash.Hash{
    word.U64{U32{a0}, U32{a1}},
    word.U64{U32{b0}, U32{b1}},
    word.U64{U32{c0}, U32{c1}},
    word.U64{U32{d0}, U32{d1}}
  }, i)
  : Bool
}:
  match a0:
    case WCon{a0_0, WCon{a0_1, WCon{a0_2, WCon{a0_3, WCon{a0_4, WCon{a0_5,
      WCon{a0_6, WCon{a0_7, WCon{a0_8, WCon{a0_9, WCon{a0_10, WCon{a0_11,
      WCon{a0_12, WCon{a0_13, WCon{a0_14, WCon{a0_15, WCon{a0_16, WCon{a0_17,
      WCon{a0_18, WCon{a0_19, WCon{a0_20, WCon{a0_21, WCon{a0_22, WCon{a0_23,
      WCon{a0_24, WCon{a0_25, WCon{a0_26, WCon{a0_27, WCon{a0_28, WCon{a0_29,
      WCon{a0_30, WCon{a0_31, WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
      match a1:
        case WCon{a1_0, WCon{a1_1, WCon{a1_2, WCon{a1_3, WCon{a1_4, WCon{a1_5,
          WCon{a1_6, WCon{a1_7, WCon{a1_8, WCon{a1_9, WCon{a1_10, WCon{a1_11,
          WCon{a1_12, WCon{a1_13, WCon{a1_14, WCon{a1_15, WCon{a1_16,
          WCon{a1_17, WCon{a1_18, WCon{a1_19, WCon{a1_20, WCon{a1_21,
          WCon{a1_22, WCon{a1_23, WCon{a1_24, WCon{a1_25, WCon{a1_26,
          WCon{a1_27, WCon{a1_28, WCon{a1_29, WCon{a1_30, WCon{a1_31,
          WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
          match b0:
            case WCon{b0_0, WCon{b0_1, WCon{b0_2, WCon{b0_3, WCon{b0_4,
              WCon{b0_5, WCon{b0_6, WCon{b0_7, WCon{b0_8, WCon{b0_9,
              WCon{b0_10, WCon{b0_11, WCon{b0_12, WCon{b0_13, WCon{b0_14,
              WCon{b0_15, WCon{b0_16, WCon{b0_17, WCon{b0_18, WCon{b0_19,
              WCon{b0_20, WCon{b0_21, WCon{b0_22, WCon{b0_23, WCon{b0_24,
              WCon{b0_25, WCon{b0_26, WCon{b0_27, WCon{b0_28, WCon{b0_29,
              WCon{b0_30, WCon{b0_31, WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
              match b1:
                case WCon{b1_0, WCon{b1_1, WCon{b1_2, WCon{b1_3, WCon{b1_4,
                  WCon{b1_5, WCon{b1_6, WCon{b1_7, WCon{b1_8, WCon{b1_9,
                  WCon{b1_10, WCon{b1_11, WCon{b1_12, WCon{b1_13, WCon{b1_14,
                  WCon{b1_15, WCon{b1_16, WCon{b1_17, WCon{b1_18, WCon{b1_19,
                  WCon{b1_20, WCon{b1_21, WCon{b1_22, WCon{b1_23, WCon{b1_24,
                  WCon{b1_25, WCon{b1_26, WCon{b1_27, WCon{b1_28, WCon{b1_29,
                  WCon{b1_30, WCon{b1_31,
                  WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
                  match c0:
                    case WCon{c0_0, WCon{c0_1, WCon{c0_2, WCon{c0_3,
                      WCon{c0_4, WCon{c0_5, WCon{c0_6, WCon{c0_7, WCon{c0_8,
                      WCon{c0_9, WCon{c0_10, WCon{c0_11, WCon{c0_12,
                      WCon{c0_13, WCon{c0_14, WCon{c0_15, WCon{c0_16,
                      WCon{c0_17, WCon{c0_18, WCon{c0_19, WCon{c0_20,
                      WCon{c0_21, WCon{c0_22, WCon{c0_23, WCon{c0_24,
                      WCon{c0_25, WCon{c0_26, WCon{c0_27, WCon{c0_28,
                      WCon{c0_29, WCon{c0_30, WCon{c0_31,
                      WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
                      match c1:
                        case WCon{c1_0, WCon{c1_1, WCon{c1_2, WCon{c1_3,
                          WCon{c1_4, WCon{c1_5, WCon{c1_6, WCon{c1_7,
                          WCon{c1_8, WCon{c1_9, WCon{c1_10, WCon{c1_11,
                          WCon{c1_12, WCon{c1_13, WCon{c1_14, WCon{c1_15,
                          WCon{c1_16, WCon{c1_17, WCon{c1_18, WCon{c1_19,
                          WCon{c1_20, WCon{c1_21, WCon{c1_22, WCon{c1_23,
                          WCon{c1_24, WCon{c1_25, WCon{c1_26, WCon{c1_27,
                          WCon{c1_28, WCon{c1_29, WCon{c1_30, WCon{c1_31,
                          WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
                          match d0:
                            case WCon{d0_0, WCon{d0_1, WCon{d0_2, WCon{d0_3,
                              WCon{d0_4, WCon{d0_5, WCon{d0_6, WCon{d0_7,
                              WCon{d0_8, WCon{d0_9, WCon{d0_10, WCon{d0_11,
                              WCon{d0_12, WCon{d0_13, WCon{d0_14, WCon{d0_15,
                              WCon{d0_16, WCon{d0_17, WCon{d0_18, WCon{d0_19,
                              WCon{d0_20, WCon{d0_21, WCon{d0_22, WCon{d0_23,
                              WCon{d0_24, WCon{d0_25, WCon{d0_26, WCon{d0_27,
                              WCon{d0_28, WCon{d0_29, WCon{d0_30, WCon{d0_31,
                              WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
                              match d1:
                                case WCon{d1_0, WCon{d1_1, WCon{d1_2,
                                  WCon{d1_3, WCon{d1_4, WCon{d1_5, WCon{d1_6,
                                  WCon{d1_7, WCon{d1_8, WCon{d1_9, WCon{d1_10,
                                  WCon{d1_11, WCon{d1_12, WCon{d1_13,
                                  WCon{d1_14, WCon{d1_15, WCon{d1_16,
                                  WCon{d1_17, WCon{d1_18, WCon{d1_19,
                                  WCon{d1_20, WCon{d1_21, WCon{d1_22,
                                  WCon{d1_23, WCon{d1_24, WCon{d1_25,
                                  WCon{d1_26, WCon{d1_27, WCon{d1_28,
                                  WCon{d1_29, WCon{d1_30, WCon{d1_31,
                                  WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}:
                                  match i:
                                    case 0n:
                                      {==}
                                    case 1n:
                                      {==}
                                    case 2n:
                                      {==}
                                    case 3n:
                                      {==}
                                    case 4n:
                                      {==}
                                    case 5n:
                                      {==}
                                    case 6n:
                                      {==}
                                    case 7n:
                                      {==}
                                    case 8n:
                                      {==}
                                    case 9n:
                                      {==}
                                    case 10n:
                                      {==}
                                    case 11n:
                                      {==}
                                    case 12n:
                                      {==}
                                    case 13n:
                                      {==}
                                    case 14n:
                                      {==}
                                    case 15n:
                                      {==}
                                    case 16n:
                                      {==}
                                    case 17n:
                                      {==}
                                    case 18n:
                                      {==}
                                    case 19n:
                                      {==}
                                    case 20n:
                                      {==}
                                    case 21n:
                                      {==}
                                    case 22n:
                                      {==}
                                    case 23n:
                                      {==}
                                    case 24n:
                                      {==}
                                    case 25n:
                                      {==}
                                    case 26n:
                                      {==}
                                    case 27n:
                                      {==}
                                    case 28n:
                                      {==}
                                    case 29n:
                                      {==}
                                    case 30n:
                                      {==}
                                    case 31n:
                                      {==}
                                    case 32n:
                                      {==}
                                    case 33n:
                                      {==}
                                    case 34n:
                                      {==}
                                    case 35n:
                                      {==}
                                    case 36n:
                                      {==}
                                    case 37n:
                                      {==}
                                    case 38n:
                                      {==}
                                    case 39n:
                                      {==}
                                    case 40n:
                                      {==}
                                    case 41n:
                                      {==}
                                    case 42n:
                                      {==}
                                    case 43n:
                                      {==}
                                    case 44n:
                                      {==}
                                    case 45n:
                                      {==}
                                    case 46n:
                                      {==}
                                    case 47n:
                                      {==}
                                    case 48n:
                                      {==}
                                    case 49n:
                                      {==}
                                    case 50n:
                                      {==}
                                    case 51n:
                                      {==}
                                    case 52n:
                                      {==}
                                    case 53n:
                                      {==}
                                    case 54n:
                                      {==}
                                    case 55n:
                                      {==}
                                    case 56n:
                                      {==}
                                    case 57n:
                                      {==}
                                    case 58n:
                                      {==}
                                    case 59n:
                                      {==}
                                    case 60n:
                                      {==}
                                    case 61n:
                                      {==}
                                    case 62n:
                                      {==}
                                    case 63n:
                                      {==}
                                    case 64n:
                                      {==}
                                    case 65n:
                                      {==}
                                    case 66n:
                                      {==}
                                    case 67n:
                                      {==}
                                    case 68n:
                                      {==}
                                    case 69n:
                                      {==}
                                    case 70n:
                                      {==}
                                    case 71n:
                                      {==}
                                    case 72n:
                                      {==}
                                    case 73n:
                                      {==}
                                    case 74n:
                                      {==}
                                    case 75n:
                                      {==}
                                    case 76n:
                                      {==}
                                    case 77n:
                                      {==}
                                    case 78n:
                                      {==}
                                    case 79n:
                                      {==}
                                    case 80n:
                                      {==}
                                    case 81n:
                                      {==}
                                    case 82n:
                                      {==}
                                    case 83n:
                                      {==}
                                    case 84n:
                                      {==}
                                    case 85n:
                                      {==}
                                    case 86n:
                                      {==}
                                    case 87n:
                                      {==}
                                    case 88n:
                                      {==}
                                    case 89n:
                                      {==}
                                    case 90n:
                                      {==}
                                    case 91n:
                                      {==}
                                    case 92n:
                                      {==}
                                    case 93n:
                                      {==}
                                    case 94n:
                                      {==}
                                    case 95n:
                                      {==}
                                    case 96n:
                                      {==}
                                    case 97n:
                                      {==}
                                    case 98n:
                                      {==}
                                    case 99n:
                                      {==}
                                    case 100n:
                                      {==}
                                    case 101n:
                                      {==}
                                    case 102n:
                                      {==}
                                    case 103n:
                                      {==}
                                    case 104n:
                                      {==}
                                    case 105n:
                                      {==}
                                    case 106n:
                                      {==}
                                    case 107n:
                                      {==}
                                    case 108n:
                                      {==}
                                    case 109n:
                                      {==}
                                    case 110n:
                                      {==}
                                    case 111n:
                                      {==}
                                    case 112n:
                                      {==}
                                    case 113n:
                                      {==}
                                    case 114n:
                                      {==}
                                    case 115n:
                                      {==}
                                    case 116n:
                                      {==}
                                    case 117n:
                                      {==}
                                    case 118n:
                                      {==}
                                    case 119n:
                                      {==}
                                    case 120n:
                                      {==}
                                    case 121n:
                                      {==}
                                    case 122n:
                                      {==}
                                    case 123n:
                                      {==}
                                    case 124n:
                                      {==}
                                    case 125n:
                                      {==}
                                    case 126n:
                                      {==}
                                    case 127n:
                                      {==}
                                    case 128n:
                                      {==}
                                    case 129n:
                                      {==}
                                    case 130n:
                                      {==}
                                    case 131n:
                                      {==}
                                    case 132n:
                                      {==}
                                    case 133n:
                                      {==}
                                    case 134n:
                                      {==}
                                    case 135n:
                                      {==}
                                    case 136n:
                                      {==}
                                    case 137n:
                                      {==}
                                    case 138n:
                                      {==}
                                    case 139n:
                                      {==}
                                    case 140n:
                                      {==}
                                    case 141n:
                                      {==}
                                    case 142n:
                                      {==}
                                    case 143n:
                                      {==}
                                    case 144n:
                                      {==}
                                    case 145n:
                                      {==}
                                    case 146n:
                                      {==}
                                    case 147n:
                                      {==}
                                    case 148n:
                                      {==}
                                    case 149n:
                                      {==}
                                    case 150n:
                                      {==}
                                    case 151n:
                                      {==}
                                    case 152n:
                                      {==}
                                    case 153n:
                                      {==}
                                    case 154n:
                                      {==}
                                    case 155n:
                                      {==}
                                    case 156n:
                                      {==}
                                    case 157n:
                                      {==}
                                    case 158n:
                                      {==}
                                    case 159n:
                                      {==}
                                    case 160n:
                                      {==}
                                    case 161n:
                                      {==}
                                    case 162n:
                                      {==}
                                    case 163n:
                                      {==}
                                    case 164n:
                                      {==}
                                    case 165n:
                                      {==}
                                    case 166n:
                                      {==}
                                    case 167n:
                                      {==}
                                    case 168n:
                                      {==}
                                    case 169n:
                                      {==}
                                    case 170n:
                                      {==}
                                    case 171n:
                                      {==}
                                    case 172n:
                                      {==}
                                    case 173n:
                                      {==}
                                    case 174n:
                                      {==}
                                    case 175n:
                                      {==}
                                    case 176n:
                                      {==}
                                    case 177n:
                                      {==}
                                    case 178n:
                                      {==}
                                    case 179n:
                                      {==}
                                    case 180n:
                                      {==}
                                    case 181n:
                                      {==}
                                    case 182n:
                                      {==}
                                    case 183n:
                                      {==}
                                    case 184n:
                                      {==}
                                    case 185n:
                                      {==}
                                    case 186n:
                                      {==}
                                    case 187n:
                                      {==}
                                    case 188n:
                                      {==}
                                    case 189n:
                                      {==}
                                    case 190n:
                                      {==}
                                    case 191n:
                                      {==}
                                    case 192n:
                                      {==}
                                    case 193n:
                                      {==}
                                    case 194n:
                                      {==}
                                    case 195n:
                                      {==}
                                    case 196n:
                                      {==}
                                    case 197n:
                                      {==}
                                    case 198n:
                                      {==}
                                    case 199n:
                                      {==}
                                    case 200n:
                                      {==}
                                    case 201n:
                                      {==}
                                    case 202n:
                                      {==}
                                    case 203n:
                                      {==}
                                    case 204n:
                                      {==}
                                    case 205n:
                                      {==}
                                    case 206n:
                                      {==}
                                    case 207n:
                                      {==}
                                    case 208n:
                                      {==}
                                    case 209n:
                                      {==}
                                    case 210n:
                                      {==}
                                    case 211n:
                                      {==}
                                    case 212n:
                                      {==}
                                    case 213n:
                                      {==}
                                    case 214n:
                                      {==}
                                    case 215n:
                                      {==}
                                    case 216n:
                                      {==}
                                    case 217n:
                                      {==}
                                    case 218n:
                                      {==}
                                    case 219n:
                                      {==}
                                    case 220n:
                                      {==}
                                    case 221n:
                                      {==}
                                    case 222n:
                                      {==}
                                    case 223n:
                                      {==}
                                    case 224n:
                                      {==}
                                    case 225n:
                                      {==}
                                    case 226n:
                                      {==}
                                    case 227n:
                                      {==}
                                    case 228n:
                                      {==}
                                    case 229n:
                                      {==}
                                    case 230n:
                                      {==}
                                    case 231n:
                                      {==}
                                    case 232n:
                                      {==}
                                    case 233n:
                                      {==}
                                    case 234n:
                                      {==}
                                    case 235n:
                                      {==}
                                    case 236n:
                                      {==}
                                    case 237n:
                                      {==}
                                    case 238n:
                                      {==}
                                    case 239n:
                                      {==}
                                    case 240n:
                                      {==}
                                    case 241n:
                                      {==}
                                    case 242n:
                                      {==}
                                    case 243n:
                                      {==}
                                    case 244n:
                                      {==}
                                    case 245n:
                                      {==}
                                    case 246n:
                                      {==}
                                    case 247n:
                                      {==}
                                    case 248n:
                                      {==}
                                    case 249n:
                                      {==}
                                    case 250n:
                                      {==}
                                    case 251n:
                                      {==}
                                    case 252n:
                                      {==}
                                    case 253n:
                                      {==}
                                    case 254n:
                                      {==}
                                    case 255n:
                                      {==}
                                    case 256n+j:
                                      match j:
                                        case 0n:
                                          {==}
                                        case 1n+k:
                                          {==}

# The i-th bit of a hash is the i-th bit of its word: the client reads it
# in one of the hash's four numbers, and the word is never made.
def Hash.bit.is(h: hash.Hash, i: Nat) -> {
  word.Word.bit(256n, hash.Hash.word(h), i) == hash.Hash.bit(h, i) : Bool
}:
  match h:
    case hash.Hash{
      word.U64{U32{a0}, U32{a1}},
      word.U64{U32{b0}, U32{b1}},
      word.U64{U32{c0}, U32{c1}},
      word.U64{U32{d0}, U32{d1}}
    }:
      Hash.bit.is.at(a0, a1, b0, b1, c0, c1, d0, d1, i)

# Two hashes whose words differ at their bit i differ there.
def Hash.differ.word(
  +x: hash.Hash,
  +y: hash.Hash,
  +i: Nat,
  d: {
    Bool.not(word.Word.bit(256n, hash.Hash.word(y), i))
    == word.Word.bit(256n, hash.Hash.word(x), i)
    : Bool
  }
) -> Hash.differ(x, y, i):
  -by = word.Word.bit(256n, hash.Hash.word(y), i)
  %Hash.bit.is(y, i) : {Bool.not(_) == hash.Hash.bit(x, i) : Bool}
  %Hash.bit.is(x, i) : {Bool.not(by) == _ : Bool}
  d

# If it is not, x and y differ there.
def Hash.split.differ(
  +x: hash.Hash,
  +y: hash.Hash,
  -s: Nat,
  es: {state.Hash.split(x, y) == s : Nat}
) -> ({False{} == Nat.is_eq(s, 256n) : Bool} -> Hash.differ(x, y, s)):
  +i = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  -G = Hash.differ(x, y, i)
  %Hash.split.old(x, y, s, es) : (
    {False{} == Nat.is_eq(_, 256n) : Bool} -> Hash.differ(x, y, _)
  )
  e => Word.split.is(
    256n,
    hash.Hash.word(x),
    hash.Hash.word(y),
    G,
    f => g => Empty.absurd(G, Nat.eq.clash(i, 256n, f)(e)),
    l => d => Hash.differ.word(x, y, i, d)
  )

# And it is under 256.
def Hash.split.under(
  +x: hash.Hash,
  +y: hash.Hash,
  -s: Nat,
  es: {state.Hash.split(x, y) == s : Nat}
) -> ({False{} == Nat.is_eq(s, 256n) : Bool} -> Nat.below(s, 256n)):
  +i = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  -G = Nat.below(i, 256n)
  %Hash.split.old(x, y, s, es) : (
    {False{} == Nat.is_eq(_, 256n) : Bool} -> Nat.below(_, 256n)
  )
  e => Word.split.is(
    256n,
    hash.Hash.word(x),
    hash.Hash.word(y),
    G,
    f => g => Empty.absurd(G, Nat.eq.clash(i, 256n, f)(e)),
    l => d => l
  )

# x and y have the same bits under their split.
def Hash.split.low(
  +x: hash.Hash,
  +y: hash.Hash,
  -s: Nat,
  es: {state.Hash.split(x, y) == s : Nat},
  +i: Nat
) -> (Nat.below(i, s) -> {hash.Hash.bit(x, i) == hash.Hash.bit(y, i) : Bool}):
  -B = Bool
  -bx = word.Word.bit(256n, hash.Hash.word(x), i)
  %Hash.split.old(x, y, s, es) : (
    Nat.below(i, _) -> {hash.Hash.bit(x, i) == hash.Hash.bit(y, i) : B}
  )
  h =>
    %Hash.bit.is(x, i) : {_ == hash.Hash.bit(y, i) : B}
    %Hash.bit.is(y, i) : {bx == _ : B}
    Word.split.low(256n, hash.Hash.word(x), hash.Hash.word(y), i, h)

# A hash's split with itself is 256.
def Hash.split.self(x: hash.Hash) -> {state.Hash.split(x, x) == 256n : Nat}:
  %Hash.same.self(x) : {state.Hash.split.if(x, x, _) == 256n : Nat}
  {==}

# Tree
# ----

# What a state may give at an address.
def Got() -> Data:
  Maybe<&2, state.Entry>

# If `same` (the split is 256), the leaf has addr.
def Leaf.hit(leaf: state.Tree, addr: hash.Hash, same: Bool) -> Data:
  match leaf same:
    case state.Leaf{k, a, b} True{}:
      {a == addr : hash.Hash}
    case leaf same:
      Unit

# The address of a leaf: d, if it is none.
def Leaf.addr(leaf: state.Tree, d: hash.Hash) -> hash.Hash:
  match leaf:
    case state.Leaf{k, a, b}:
      a
    case leaf:
      d

# The split is that of addr and of the leaf's address.
def Leaf.splits(leaf: state.Tree, +addr: hash.Hash, split: Nat) -> Data:
  {state.Hash.split(Leaf.addr(leaf, addr), addr) == split : Nat}

# The leaf that addr leads to under a node's sides, by its bit there.
def Tree.near.by(
  zero: state.Tree, one: state.Tree, +addr: hash.Hash, side: Bool
) -> state.Tree:
  word.Bool.if(
    state.Tree,
    side,
    u => state.Tree.near(one, addr),
    u => state.Tree.near(zero, addr)
  )

# The set of a node, by whether its bit is under the split and by addr's
# bit there.
def Tree.set.by(
  kept: state.Age,
  bit: Nat,
  +zero: state.Tree,
  +one: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  below: Bool,
  side: Bool
) -> state.Tree:
  O.Tree.set.if(
    kept,
    bit,
    zero,
    one,
    split,
    addr,
    body,
    u => O.Tree.set(zero, split, addr, body),
    u => O.Tree.set(one, split, addr, body),
    below,
    side
  )

# A leaf put beside `whole`, on the side of its bit `split`, is got at
# its address.
def Tree.new.read(
  +whole: state.Tree, +split: Nat, +addr: hash.Hash, +body: state.Entry
) -> {
  O.Tree.get(
    state.Tree.set.new(
      whole, split, state.Leaf{state.New{}, addr, body},
      hash.Hash.bit(addr, split)
    ),
    addr
  )
  == Some{body}
  : Got()
}:
  -T = state.Tree
  -l = {state.Leaf{state.New{}, addr, body} : T}
  -near = state.Tree.near(whole, addr)
  Bool.case(
    hash.Hash.bit(addr, split),
    s => {
      O.Tree.get(state.Tree.set.new(whole, split, l, s), addr)
      == Some{body}
      : Got()
    },
    f =>
      %f : {
        state.Tree.get.go(word.Bool.if(T, _, u => l, u => near), addr)
        == Some{body}
        : Got()
      }
      %Hash.same.self(addr) : {state.Tree.get.if(body, _) == Some{body} : Got()}
      {==}
    ,
    f =>
      %f : {
        state.Tree.get.go(word.Bool.if(T, _, u => near, u => l), addr)
        == Some{body}
        : Got()
      }
      %Hash.same.self(addr) : {state.Tree.get.if(body, _) == Some{body} : Got()}
      {==}
  )

# What is set at an address is got there, if the leaf that the address
# leads to has it when the split is 256.
def Tree.set.read(
  +t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  h: Leaf.hit(state.Tree.near(t, addr), addr, Nat.is_eq(split, 256n))
) -> {
  O.Tree.get(O.Tree.set(t, split, addr, body), addr) == Some{body}
  : Got()
}:
  match t:
    case state.Void{}:
      %Hash.same.self(addr) : {state.Tree.get.if(body, _) == Some{body} : Got()}
      {==}
    case state.Far{at}:
      %Hash.same.self(addr) : {state.Tree.get.if(body, _) == Some{body} : Got()}
      {==}
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      -G = {
        c => {state.Tree.get.if(body, c) == Some{body} : Got()}
        : Bool -> Data
      }
      Bool.case(
        Nat.is_eq(split, 256n),
        c => Leaf.hit(l, addr, c) -> {
          O.Tree.get(O.Tree.set.end(l, split, addr, body, c), addr)
          == Some{body}
          : Got()
        },
        e => h =>
          %h : G(hash.Hash.same(a, _))
          %Hash.same.self(a) : G(_)
          {==}
        ,
        e => h => Tree.new.read(l, split, addr, body)
      )(h)
    case state.Node{+k, +bit, +zero, +one}:
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      -z = O.Tree.set(zero, split, addr, body)
      -o = O.Tree.set(one, split, addr, body)
      -H = {
        w => Leaf.hit(
          Tree.near.by(zero, one, addr, w), addr, Nat.is_eq(split, 256n)
        )
        : Bool -> Data
      }
      -G = {
        t => {O.Tree.get(t, addr) == Some{body} : Got()}
        : state.Tree -> Data
      }
      -L = {
        x => y => w => {
          state.Tree.get.go(Tree.near.by(x, y, addr, w), addr) == Some{body}
          : Got()
        }
        : state.Tree -> state.Tree -> Bool -> Data
      }
      -S = {
        b => w => G(Tree.set.by(k, bit, zero, one, split, addr, body, b, w))
        : Bool -> Bool -> Data
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => H(hash.Hash.bit(addr, bit)) -> S(b)(hash.Hash.bit(addr, bit)),
        e => Bool.case(
          hash.Hash.bit(addr, bit),
          w => H(w) -> S(True{})(w),
          f => h =>
            %f : L(zero)(o)(_)
            Tree.set.read(one, split, addr, body, h)
          ,
          f => h =>
            %f : L(z)(one)(_)
            Tree.set.read(zero, split, addr, body, h)
        ),
        e => h => Tree.new.read(n, split, addr, body)
      )(h)

# The leaf that addr leads to has addr, if State.set.go says 256 of it.
def State.set.hit(leaf: state.Tree, +addr: hash.Hash) ->
  Leaf.hit(leaf, addr, Nat.is_eq(O.State.set.go(leaf, addr), 256n)):
  match leaf:
    case state.Void{}:
      Unit{}
    case state.Far{at}:
      Unit{}
    case state.Leaf{k, +a, b}:
      -l = {state.Leaf{k, a, b} : state.Tree}
      Bool.case(
        Nat.is_eq(state.Hash.split(a, addr), 256n),
        c => Leaf.hit(l, addr, c),
        e => Hash.split.same(a, addr, state.Hash.split(a, addr), {==})(e),
        e => Unit{}
      )
    case state.Node{k, bit, zero, one}:
      Unit{}

# x and y have the same bits under n: their split is not under n.
def Hash.alike(x: hash.Hash, y: hash.Hash, n: Nat) -> Data:
  {False{} == Nat.is_lt(state.Hash.split(x, y), n) : Bool}

# Then they have the same bit i, for i under n.
def Hash.alike.at(
  +x: hash.Hash,
  +y: hash.Hash,
  n: Nat,
  +i: Nat,
  a: Hash.alike(x, y, n),
  lt: Nat.below(i, n)
) -> {hash.Hash.bit(x, i) == hash.Hash.bit(y, i) : Bool}:
  +s = state.Hash.split(x, y)
  Hash.split.low(x, y, s, {==}, i)(Nat.below.past(i, n, s, lt, a))

# Two hashes with the bits of p under n have the same bit i, for i
# under n.
def Hash.alike.pair(
  +x: hash.Hash,
  +y: hash.Hash,
  +p: hash.Hash,
  +n: Nat,
  +i: Nat,
  xp: Hash.alike(x, p, n),
  yp: Hash.alike(y, p, n),
  +lt: Nat.below(i, n)
) -> {hash.Hash.bit(x, i) == hash.Hash.bit(y, i) : Bool}:
  -B = Bool
  -xi = hash.Hash.bit(x, i)
  -yi = hash.Hash.bit(y, i)
  -pi = hash.Hash.bit(p, i)
  Equal.trans(
    B,
    xi,
    pi,
    yi,
    Hash.alike.at(x, p, n, i, xp, lt),
    Equal.sym(B, yi, pi, Hash.alike.at(y, p, n, i, yp, lt))
  )

# Two hashes with the same bit i, for each i under n, n at most 256, are
# alike under n.
def Hash.alike.make(
  +x: hash.Hash,
  +y: hash.Hash,
  +n: Nat,
  le: {False{} == Nat.is_lt(256n, n) : Bool},
  h: @i: Nat -> Nat.below(i, n) ->
    {hash.Hash.bit(x, i) == hash.Hash.bit(y, i) : Bool}
) -> Hash.alike(x, y, n):
  -B = Bool
  -G = {False{} == True{} : Bool}
  +s = word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))
  %Hash.split.word(x, y) : {False{} == Nat.is_lt(_, n) : B}
  Bool.case(
    Nat.is_lt(s, n),
    c => {False{} == c : Bool},
    +e => Word.split.is(
      256n,
      hash.Hash.word(x),
      hash.Hash.word(y),
      G,
      f => g =>
        %Equal.sym(B, True{}, Nat.is_lt(s, n), e) : {False{} == _ : B}
        %Equal.sym(Nat, s, 256n, f) : {False{} == Nat.is_lt(_, n) : B}
        le
      ,
      l => d => Empty.absurd(
        G,
        Bool.not.clash(
          hash.Hash.bit(y, s),
          Equal.trans(
            B,
            Bool.not(hash.Hash.bit(y, s)),
            hash.Hash.bit(x, s),
            hash.Hash.bit(y, s),
            Hash.differ.word(x, y, s, d),
            h(s)(e)
          )
        )
      )
    ),
    e => {==}
  )

# A hash is alike to itself under n, n under 256.
def Hash.alike.self(x: hash.Hash, n: Nat, lt: Nat.below(n, 256n)) ->
  Hash.alike(x, x, n):
  -s = state.Hash.split(x, x)
  %Equal.sym(Nat, s, 256n, Hash.split.self(x)) : {
    False{} == Nat.is_lt(_, n) : Bool
  }
  Nat.below.back(n, 256n, lt)

# Two hashes are alike under their split.
def Hash.alike.split(
  +x: hash.Hash, +y: hash.Hash, -s: Nat, es: {state.Hash.split(x, y) == s : Nat}
) -> Hash.alike(x, y, s):
  %es : {False{} == Nat.is_lt(state.Hash.split(x, y), _) : Bool}
  Nat.below.self(state.Hash.split(x, y))

# No two hashes that have the same bit n differ at their bit s, if n is
# s.
def Hash.differ.clash(
  -x: hash.Hash,
  +y: hash.Hash,
  +n: Nat,
  -s: Nat,
  same: {n == s : Nat},
  e: {hash.Hash.bit(y, n) == hash.Hash.bit(x, n) : Bool}
) -> (Hash.differ(x, y, s) -> Empty):
  -B = Bool
  -i = hash.Hash.bit(x, n)
  -j = hash.Hash.bit(y, n)
  %same : (Hash.differ(x, y, _) -> Empty)
  d => Bool.not.clash(
    hash.Hash.bit(y, n),
    Equal.trans(B, Bool.not(j), i, j, d, Equal.sym(B, j, i, e))
  )

# x has the bits of p under n, and its bit n is `side`.
def Leaf.fits(+x: hash.Hash, p: hash.Hash, +n: Nat, side: Bool) -> Data:
  +Sigma<Hash.alike(x, p, n), _ => {side == hash.Hash.bit(x, n) : Bool}>

# Each leaf of the tree fits.
def Tree.fits(t: state.Tree, +p: hash.Hash, +n: Nat, +side: Bool) -> Data:
  match t:
    case state.Void{}:
      Unit
    case state.Far{at}:
      Unit
    case state.Leaf{k, a, b}:
      Leaf.fits(a, p, n, side)
    case state.Node{k, bit, zero, one}:
      +Sigma<Tree.fits(zero, p, n, side), _ => Tree.fits(one, p, n, side)>

# The sides of a node part at its bit, and have the bits of p under it.
def Tree.parts.of(
  zero: state.Tree, one: state.Tree, +bit: Nat, +p: hash.Hash
) -> Data:
  +Sigma<Tree.fits(zero, p, bit, False{}), _ => Tree.fits(one, p, bit, True{})>

# They do so of some p.
def Tree.parts(bit: Nat, zero: state.Tree, one: state.Tree) -> Data:
  +Sigma<hash.Hash, p => Tree.parts.of(zero, one, bit, p)>

# The two sides of a node are sound, and part at its bit.
def Tree.sound.of(
  zero: Data, one: Data, bit: Nat, z: state.Tree, o: state.Tree
) -> Data:
  +Sigma<zero, _ => +Sigma<one, _ => Tree.parts(bit, z, o)>>

# The tree is not empty, and each node of it has a bit under 256 and
# sound sides, which part at it.
def Tree.sound(t: state.Tree) -> Data:
  match t:
    case state.Void{}:
      Empty
    case state.Far{at}:
      Empty
    case state.Leaf{k, a, b}:
      Unit
    case state.Node{+k, +bit, +zero, +one}:
      -sides = Tree.sound.of(
        Tree.sound(zero), Tree.sound(one), bit, zero, one
      )
      +Sigma<Nat.below(bit, 256n), _ => sides>

# A node of a bit under 256, whose sides are sound, part at that bit and
# have the bits of p under it, is sound.
def Tree.sound.node(
  -k: state.Age,
  -bit: Nat,
  -zero: state.Tree,
  -one: state.Tree,
  lt: Nat.below(bit, 256n),
  sz: Tree.sound(zero),
  so: Tree.sound(one),
  p: hash.Hash,
  hz: Tree.fits(zero, p, bit, False{}),
  ho: Tree.fits(one, p, bit, True{})
) -> Tree.sound(state.Node{k, bit, zero, one}):
  (lt, (sz, (so, (p, (hz, ho)))))

# The first and the second of two.
def Both.fst(-A: Data, -B: Data, p: +Sigma<A, _ => B>) -> A:
  (a, b) = p
  a

def Both.snd(-A: Data, -B: Data, p: +Sigma<A, _ => B>) -> B:
  (a, b) = p
  b

# The leaf that addr leads to fits what every leaf fits.
def Tree.fits.near(
  t: state.Tree,
  +addr: hash.Hash,
  +p: hash.Hash,
  +n: Nat,
  +side: Bool,
  h: Tree.fits(t, p, n, side),
  s: Tree.sound(t)
) -> Leaf.fits(Leaf.addr(state.Tree.near(t, addr), addr), p, n, side):
  match t:
    case state.Void{}:
      Empty.absurd(Leaf.fits(addr, p, n, side), s)
    case state.Far{at}:
      Empty.absurd(Leaf.fits(addr, p, n, side), s)
    case state.Leaf{k, a, b}:
      h
    case state.Node{+k, +bit, +zero, +one}:
      (hz, ho) = h
      (lt, (sz, (so, parts))) = s
      Bool.case(
        hash.Hash.bit(addr, bit),
        w => Leaf.fits(
          Leaf.addr(Tree.near.by(zero, one, addr, w), addr), p, n, side
        ),
        f => Tree.fits.near(one, addr, p, n, side, ho, so),
        f => Tree.fits.near(zero, addr, p, n, side, hz, sz)
      )

# The leaf that addr leads to under a node fits the node's p, on the
# side of addr's bit.
def Tree.near.side(
  -k: state.Age,
  +bit: Nat,
  +zero: state.Tree,
  +one: state.Tree,
  +addr: hash.Hash,
  +p: hash.Hash,
  hz: Tree.fits(zero, p, bit, False{}),
  ho: Tree.fits(one, p, bit, True{}),
  sz: Tree.sound(zero),
  so: Tree.sound(one)
) -> Leaf.fits(
  Leaf.addr(state.Tree.near(state.Node{k, bit, zero, one}, addr), addr),
  p,
  bit,
  hash.Hash.bit(addr, bit)
):
  Bool.case(
    hash.Hash.bit(addr, bit),
    w => Leaf.fits(
      Leaf.addr(Tree.near.by(zero, one, addr, w), addr), p, bit, w
    ),
    f => Tree.fits.near(one, addr, p, bit, True{}, ho, so),
    f => Tree.fits.near(zero, addr, p, bit, False{}, hz, sz)
  )

# A leaf x that fits p under `bit` has the bits of addr under `split`,
# and not its bit `split`: for `at` has those of p under `bit`, `split`
# is its split with addr, and is under `bit`.
def Leaf.off(
  +x: hash.Hash,
  +p: hash.Hash,
  +bit: Nat,
  -side: Bool,
  +split: Nat,
  +addr: hash.Hash,
  +at: hash.Hash,
  +ap: Hash.alike(at, p, bit),
  d: Hash.differ(at, addr, split),
  +l: Nat.below(split, bit),
  lt: Nat.below(bit, 256n),
  +es: {state.Hash.split(at, addr) == split : Nat},
  h: Leaf.fits(x, p, bit, side)
) -> Leaf.fits(x, addr, split, Bool.not(hash.Hash.bit(addr, split))):
  (+xp, hs) = h
  -B = Bool
  -xi = {i => hash.Hash.bit(x, i) : Nat -> Bool}
  -ai = {i => hash.Hash.bit(at, i) : Nat -> Bool}
  -di = {i => hash.Hash.bit(addr, i) : Nat -> Bool}
  (
    Hash.alike.make(
      x,
      addr,
      split,
      Nat.below.back(split, 256n, Nat.below.trans(split, bit, 256n, l, lt)),
      +i => +li => Equal.trans(
        B,
        xi(i),
        ai(i),
        di(i),
        Hash.alike.pair(
          x, at, p, bit, i, xp, ap, Nat.below.trans(i, split, bit, li, l)
        ),
        Hash.split.low(at, addr, split, es, i)(li)
      )
    ),
    Equal.trans(
      B,
      Bool.not(di(split)),
      ai(split),
      xi(split),
      d,
      Hash.alike.pair(at, x, p, bit, split, ap, xp, l)
    )
  )

# So has each leaf of a tree whose leaves fit p under `bit`.
def Tree.off(
  t: state.Tree,
  +p: hash.Hash,
  +bit: Nat,
  -side: Bool,
  +split: Nat,
  +addr: hash.Hash,
  +at: hash.Hash,
  +ap: Hash.alike(at, p, bit),
  +d: Hash.differ(at, addr, split),
  +l: Nat.below(split, bit),
  +lt: Nat.below(bit, 256n),
  +es: {state.Hash.split(at, addr) == split : Nat},
  h: Tree.fits(t, p, bit, side)
) -> Tree.fits(t, addr, split, Bool.not(hash.Hash.bit(addr, split))):
  match t:
    case state.Void{}:
      Unit{}
    case state.Far{at}:
      Unit{}
    case state.Leaf{k, x, b}:
      Leaf.off(x, p, bit, side, split, addr, at, ap, d, l, lt, es, h)
    case state.Node{kept, k, zero, one}:
      (hz, ho) = h
      (
        Tree.off(zero, p, bit, side, split, addr, at, ap, d, l, lt, es, hz),
        Tree.off(one, p, bit, side, split, addr, at, ap, d, l, lt, es, ho)
      )

# The split is where a new node goes over t: t's own bit is not under
# it, or t is a leaf of another address.
def Tree.top(t: state.Tree, split: Nat) -> Data:
  match t:
    case state.Void{}:
      Unit
    case state.Far{at}:
      Unit
    case state.Leaf{k, a, b}:
      {False{} == Nat.is_eq(split, 256n) : Bool}
    case state.Node{k, bit, zero, one}:
      {False{} == Nat.is_lt(bit, split) : Bool}

# Then each leaf of t has the bits of addr under the split, and not its
# bit there: the split is that of addr and of the leaf it leads to.
def Tree.set.off(
  t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +es: Leaf.splits(state.Tree.near(t, addr), addr, split),
  s: Tree.sound(t),
  +e: Tree.top(t, split)
) -> Tree.fits(t, addr, split, Bool.not(hash.Hash.bit(addr, split))):
  match t:
    case state.Void{}:
      Unit{}
    case state.Far{at}:
      Unit{}
    case state.Leaf{k, +a, b}:
      (
        Hash.alike.split(a, addr, split, es),
        Hash.split.differ(a, addr, split, es)(e)
      )
    case state.Node{+k, +bit, +zero, +one}:
      (+lt, (sz, (so, (+p, (+hz, +ho))))) = s
      +at = Leaf.addr(
        state.Tree.near(state.Node{k, bit, zero, one}, addr), addr
      )
      +fa = Tree.near.side(k, bit, zero, one, addr, p, hz, ho, sz, so)
      -A = Hash.alike(at, p, bit)
      -S = {hash.Hash.bit(addr, bit) == hash.Hash.bit(at, bit) : Bool}
      +ap = Both.fst(A, S, fa)
      +ne = Bool.case(
        Nat.is_eq(split, 256n),
        c => {False{} == c : Bool},
        f => Empty.absurd(
          {False{} == True{} : Bool},
          Cmp.lt.clash(
            Nat.cmp(split, 256n), Nat.below.from(split, bit, 256n, e, lt), f
          )
        ),
        f => {==}
      )
      +d = Hash.split.differ(at, addr, split, es)(ne)
      +l = Nat.below.not(
        bit,
        split,
        Nat.below(split, bit),
        e,
        f => Empty.absurd(
          Nat.below(split, bit),
          Hash.differ.clash(at, addr, bit, split, f, Both.snd(A, S, fa))(d)
        ),
        g => g
      )
      (
        Tree.off(zero, p, bit, False{}, split, addr, at, ap, d, l, lt, es, hz),
        Tree.off(one, p, bit, True{}, split, addr, at, ap, d, l, lt, es, ho)
      )

# The other addresses
# -------------------

# A tree whose leaves have the bit `split` v has nothing at an address
# whose bit `split` is not v.
def Tree.get.none(
  t: state.Tree,
  +other: hash.Hash,
  +split: Nat,
  +p: hash.Hash,
  +v: Bool,
  off: Tree.fits(t, p, split, v),
  +g: {Bool.not(v) == hash.Hash.bit(other, split) : Bool}
) -> {None{} == O.Tree.get(t, other) : Got()}:
  match t:
    case state.Void{}:
      {==}
    case state.Far{at}:
      {==}
    case state.Leaf{k, +x, b}:
      (xp, sd) = off
      %Hash.clash(x, other, split, v, sd, g) : {
        None{} == state.Tree.get.if(b, _) : Got()
      }
      {==}
    case state.Node{k, bit, +zero, +one}:
      (hz, ho) = off
      Bool.case(
        hash.Hash.bit(other, bit),
        w => {
          None{}
          == state.Tree.get.go(Tree.near.by(zero, one, other, w), other)
          : Got()
        },
        f => Tree.get.none(one, other, split, p, v, ho, g),
        f => Tree.get.none(zero, other, split, p, v, hz, g)
      )

# A leaf put beside `whole` leaves what `whole` has at every other
# address, if no leaf of `whole` has its bit `split`.
def Tree.new.keep(
  +whole: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  +other: hash.Hash,
  +nope: {False{} == hash.Hash.same(addr, other) : Bool},
  off: Tree.fits(whole, addr, split, Bool.not(hash.Hash.bit(addr, split)))
) -> {
  O.Tree.get(
    state.Tree.set.new(
      whole, split, state.Leaf{state.New{}, addr, body},
      hash.Hash.bit(addr, split)
    ),
    other
  )
  == O.Tree.get(whole, other)
  : Got()
}:
  -T = state.Tree
  -l = {state.Leaf{state.New{}, addr, body} : T}
  -near = state.Tree.near(whole, other)
  -was = O.Tree.get(whole, other)
  Bool.case(
    hash.Hash.bit(addr, split),
    s => Tree.fits(whole, addr, split, Bool.not(s)) -> {
      O.Tree.get(state.Tree.set.new(whole, split, l, s), other) == was
      : Got()
    },
    f => off => Bool.case(
      hash.Hash.bit(other, split),
      w => {
        state.Tree.get.go(word.Bool.if(T, w, u => l, u => near), other) == was
        : Got()
      },
      g =>
        %nope : {state.Tree.get.if(body, _) == was : Got()}
        Tree.get.none(whole, other, split, addr, False{}, off, g)
      ,
      g => {==}
    ),
    f => off => Bool.case(
      hash.Hash.bit(other, split),
      w => {
        state.Tree.get.go(word.Bool.if(T, w, u => near, u => l), other) == was
        : Got()
      },
      g => {==},
      g =>
        %nope : {state.Tree.get.if(body, _) == was : Got()}
        Tree.get.none(whole, other, split, addr, True{}, off, g)
    )
  )(off)

# A set leaves what a sound tree has at every other address: the split
# is that of addr and of the leaf it leads to.
def Tree.set.keep(
  +t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  +other: hash.Hash,
  +nope: {False{} == hash.Hash.same(addr, other) : Bool},
  +es: Leaf.splits(state.Tree.near(t, addr), addr, split),
  +s: Tree.sound(t)
) -> {
  O.Tree.get(O.Tree.set(t, split, addr, body), other)
  == O.Tree.get(t, other)
  : Got()
}:
  match t:
    case state.Void{}:
      -G = {
        O.Tree.get(
          state.Leaf{state.New{}, addr, body}, other
        ) == None{} : Got()
      }
      Empty.absurd(G, s)
    case state.Far{at}:
      -G = {
        O.Tree.get(
          state.Leaf{state.New{}, addr, body}, other
        ) == None{} : Got()
      }
      Empty.absurd(G, s)
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      -G = {
        c => {state.Tree.get.if(body, c) == state.Tree.get.if(b, c) : Got()}
        : Bool -> Data
      }
      Bool.case(
        Nat.is_eq(split, 256n),
        c => {
          O.Tree.get(O.Tree.set.end(l, split, addr, body, c), other)
          == O.Tree.get(l, other)
          : Got()
        },
        e =>
          %Equal.sym(
            hash.Hash, a, addr, Hash.split.same(a, addr, split, es)(e)
          ) : G(hash.Hash.same(_, other))
          %nope : G(_)
          {==}
        ,
        e => Tree.new.keep(
          l,
          split,
          addr,
          body,
          other,
          nope,
          Tree.set.off(l, split, addr, es, Unit{}, e)
        )
      )
    case state.Node{+k, +bit, +zero, +one}:
      (lt, (sz, (so, parts))) = s
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      -z = O.Tree.set(zero, split, addr, body)
      -o = O.Tree.set(one, split, addr, body)
      -L = {
        x => y => w => state.Tree.get.go(Tree.near.by(x, y, other, w), other)
        : state.Tree -> state.Tree -> Bool -> Got()
      }
      -S = {
        b => w => {
          O.Tree.get(
            Tree.set.by(k, bit, zero, one, split, addr, body, b, w), other
          )
          == O.Tree.get(n, other)
          : Got()
        }
        : Bool -> Bool -> Data
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => S(b)(hash.Hash.bit(addr, bit)),
        e => Bool.case(
          hash.Hash.bit(addr, bit),
          w => Leaf.splits(Tree.near.by(zero, one, addr, w), addr, split) ->
            S(True{})(w),
          f => es => Bool.case(
            hash.Hash.bit(other, bit),
            w => {L(zero)(o)(w) == L(zero)(one)(w) : Got()},
            g => Tree.set.keep(one, split, addr, body, other, nope, es, so),
            g => {==}
          ),
          f => es => Bool.case(
            hash.Hash.bit(other, bit),
            w => {L(z)(one)(w) == L(zero)(one)(w) : Got()},
            g => {==},
            g => Tree.set.keep(zero, split, addr, body, other, nope, es, sz)
          )
        )(es),
        e => Tree.new.keep(
          n,
          split,
          addr,
          body,
          other,
          nope,
          Tree.set.off(n, split, addr, es, s, e)
        )
      )

# A set keeps the invariant
# -------------------------

# A leaf put beside `whole` fits what it and each leaf of `whole` fit.
def Tree.new.fits(
  whole: state.Tree,
  split: Nat,
  +addr: hash.Hash,
  body: state.Entry,
  -p: hash.Hash,
  -n: Nat,
  -side: Bool,
  +h: Tree.fits(whole, p, n, side),
  +x: Leaf.fits(addr, p, n, side)
) -> Tree.fits(
  state.Tree.set.new(
    whole, split, state.Leaf{state.New{}, addr, body},
    hash.Hash.bit(addr, split)
  ),
  p,
  n,
  side
):
  -l = {state.Leaf{state.New{}, addr, body} : state.Tree}
  Bool.case(
    hash.Hash.bit(addr, split),
    s => Tree.fits(state.Tree.set.new(whole, split, l, s), p, n, side),
    f => (h, x),
    f => (x, h)
  )

# The tree after a set fits what the address set and each leaf fit.
def Tree.set.fits(
  t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  +p: hash.Hash,
  +n: Nat,
  +side: Bool,
  +h: Tree.fits(t, p, n, side),
  +x: Leaf.fits(addr, p, n, side)
) -> Tree.fits(O.Tree.set(t, split, addr, body), p, n, side):
  match t:
    case state.Void{}:
      x
    case state.Far{at}:
      x
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      Bool.case(
        Nat.is_eq(split, 256n),
        c => Tree.fits(
          O.Tree.set.end(l, split, addr, body, c), p, n, side
        ),
        e => h,
        e => Tree.new.fits(l, split, addr, body, p, n, side, h, x)
      )
    case state.Node{+k, +bit, +zero, +one}:
      (+hz, +ho) = h
      +nd = {state.Node{k, bit, zero, one} : state.Tree}
      -S = {
        b => w => Tree.fits(
          Tree.set.by(k, bit, zero, one, split, addr, body, b, w), p, n, side
        )
        : Bool -> Bool -> Data
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => S(b)(hash.Hash.bit(addr, bit)),
        e => Bool.case(
          hash.Hash.bit(addr, bit),
          w => S(True{})(w),
          f => (hz, Tree.set.fits(one, split, addr, body, p, n, side, ho, x)),
          f => (Tree.set.fits(zero, split, addr, body, p, n, side, hz, x), ho)
        ),
        e => Tree.new.fits(nd, split, addr, body, p, n, side, (hz, ho), x)
      )

# addr has the bits of p under `bit`: for `at` has them, and its split
# with addr is over `bit`.
def Leaf.under(
  +at: hash.Hash,
  +addr: hash.Hash,
  +p: hash.Hash,
  +bit: Nat,
  +split: Nat,
  +es: {state.Hash.split(at, addr) == split : Nat},
  +e: Nat.below(bit, split),
  lt: Nat.below(bit, 256n),
  +ap: Hash.alike(at, p, bit)
) -> Hash.alike(addr, p, bit):
  -B = Bool
  -pi = {i => hash.Hash.bit(p, i) : Nat -> Bool}
  -ai = {i => hash.Hash.bit(at, i) : Nat -> Bool}
  -di = {i => hash.Hash.bit(addr, i) : Nat -> Bool}
  Hash.alike.make(
    addr,
    p,
    bit,
    Nat.below.back(bit, 256n, lt),
    +i => +li => Equal.trans(
      B,
      di(i),
      ai(i),
      pi(i),
      Equal.sym(
        B,
        ai(i),
        di(i),
        Hash.split.low(at, addr, split, es, i)(
          Nat.below.trans(i, bit, split, li, e)
        )
      ),
      Hash.alike.at(at, p, bit, i, ap, li)
    )
  )

# A leaf put beside a sound `whole`, under a new node of a bit under
# 256, makes a sound tree, if each leaf of `whole` has the bits of addr
# under that bit, and not its bit there.
def Tree.new.sound(
  +whole: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  body: state.Entry,
  +sw: Tree.sound(whole),
  +lt: Nat.below(split, 256n),
  off: Tree.fits(whole, addr, split, Bool.not(hash.Hash.bit(addr, split)))
) -> Tree.sound(
  state.Tree.set.new(
    whole, split, state.Leaf{state.New{}, addr, body},
    hash.Hash.bit(addr, split)
  )
):
  -l = {state.Leaf{state.New{}, addr, body} : state.Tree}
  Bool.case(
    hash.Hash.bit(addr, split),
    s => Tree.fits(whole, addr, split, Bool.not(s)) ->
      Tree.sound(state.Tree.set.new(whole, split, l, s)),
    f => off => Tree.sound.node(
      state.New{},
      split,
      whole,
      l,
      lt,
      sw,
      Unit{},
      addr,
      off,
      (Hash.alike.self(addr, split, lt), f)
    ),
    f => off => Tree.sound.node(
      state.New{},
      split,
      l,
      whole,
      lt,
      Unit{},
      sw,
      addr,
      (Hash.alike.self(addr, split, lt), f),
      off
    )
  )(off)

# addr fits what the leaves of a sound t fit under `bit`, on the side of
# its own bit there: for its split with the leaf that it leads to in t
# is over `bit`.
def Tree.set.on(
  +t: state.Tree,
  +addr: hash.Hash,
  +p: hash.Hash,
  +bit: Nat,
  +side: Bool,
  +split: Nat,
  es: Leaf.splits(state.Tree.near(t, addr), addr, split),
  e: Nat.below(bit, split),
  lt: Nat.below(bit, 256n),
  h: Tree.fits(t, p, bit, side),
  s: Tree.sound(t),
  f: {side == hash.Hash.bit(addr, bit) : Bool}
) -> Leaf.fits(addr, p, bit, side):
  +at = Leaf.addr(state.Tree.near(t, addr), addr)
  -A = Hash.alike(at, p, bit)
  -S = {side == hash.Hash.bit(at, bit) : Bool}
  ap = Both.fst(A, S, Tree.fits.near(t, addr, p, bit, side, h, s))
  (Leaf.under(at, addr, p, bit, split, es, e, lt, ap), f)

# A set makes of a sound tree a sound tree: the split is that of addr
# and of the leaf it leads to.
def Tree.set.sound(
  +t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  +es: Leaf.splits(state.Tree.near(t, addr), addr, split),
  +s: Tree.sound(t)
) -> Tree.sound(O.Tree.set(t, split, addr, body)):
  match t:
    case state.Void{}:
      Empty.absurd(Unit, s)
    case state.Far{at}:
      Empty.absurd(Unit, s)
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      Bool.case(
        Nat.is_eq(split, 256n),
        c => Tree.sound(O.Tree.set.end(l, split, addr, body, c)),
        e => Unit{},
        +e => Tree.new.sound(
          l,
          split,
          addr,
          body,
          Unit{},
          Hash.split.under(a, addr, split, es)(e),
          Tree.set.off(l, split, addr, es, Unit{}, e)
        )
      )
    case state.Node{+k, +bit, +zero, +one}:
      (+lt, (+sz, (+so, (+p, (+hz, +ho))))) = s
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      -z = O.Tree.set(zero, split, addr, body)
      -o = O.Tree.set(one, split, addr, body)
      -S = {
        b => w => Tree.sound(
          Tree.set.by(k, bit, zero, one, split, addr, body, b, w)
        )
        : Bool -> Bool -> Data
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => S(b)(hash.Hash.bit(addr, bit)),
        +e => Bool.case(
          hash.Hash.bit(addr, bit),
          w => Leaf.splits(Tree.near.by(zero, one, addr, w), addr, split) ->
            S(True{})(w),
          +f => +es => Tree.sound.node(
            state.New{},
            bit,
            zero,
            o,
            lt,
            sz,
            Tree.set.sound(one, split, addr, body, es, so),
            p,
            hz,
            Tree.set.fits(
              one,
              split,
              addr,
              body,
              p,
              bit,
              True{},
              ho,
              Tree.set.on(
                one, addr, p, bit, True{}, split, es, e, lt, ho, so, f
              )
            )
          ),
          +f => +es => Tree.sound.node(
            state.New{},
            bit,
            z,
            one,
            lt,
            Tree.set.sound(zero, split, addr, body, es, sz),
            so,
            p,
            Tree.set.fits(
              zero,
              split,
              addr,
              body,
              p,
              bit,
              False{},
              hz,
              Tree.set.on(
                zero, addr, p, bit, False{}, split, es, e, lt, hz, sz, f
              )
            ),
            ho
          )
        )(es),
        +e => Tree.new.sound(
          n,
          split,
          addr,
          body,
          s,
          Nat.below.from(split, bit, 256n, e, lt),
          Tree.set.off(n, split, addr, es, s, e)
        )
      )

# The states that sets made
# -------------------------

# The tree is empty or sound.
def Tree.root(t: state.Tree) -> Data:
  match t:
    case state.Void{}:
      Unit
    case state.Far{at}:
      Unit
    case state.Leaf{k, a, b}:
      Unit
    case state.Node{k, bit, zero, one}:
      Tree.sound(state.Node{k, bit, zero, one})

def Tree.sound.root(t: state.Tree, s: Tree.sound(t)) -> Tree.root(t):
  match t:
    case state.Void{}:
      Unit{}
    case state.Far{at}:
      Unit{}
    case state.Leaf{k, a, b}:
      Unit{}
    case state.Node{k, bit, zero, one}:
      s

# What State.set.go says is the split of addr and of the leaf's address.
def State.set.go.is(leaf: state.Tree, +addr: hash.Hash) -> {
  state.Hash.split(Leaf.addr(leaf, addr), addr)
  == O.State.set.go(leaf, addr)
  : Nat
}:
  match leaf:
    case state.Void{}:
      Hash.split.self(addr)
    case state.Far{at}:
      Hash.split.self(addr)
    case state.Leaf{k, a, b}:
      {==}
    case state.Node{k, bit, zero, one}:
      Hash.split.self(addr)

# State.set makes of a sound tree a sound tree.
def State.set.in(
  +t: state.Tree, +addr: hash.Hash, +body: state.Entry, +s: Tree.sound(t)
) -> Tree.sound(O.State.set(t, addr, body)):
  Tree.set.sound(
    t,
    O.State.set.go(state.Tree.near(t, addr), addr),
    addr,
    body,
    State.set.go.is(state.Tree.near(t, addr), addr),
    s
  )

# And of an empty or sound tree an empty or sound one.
def State.set.sound(
  +t: state.Tree, +addr: hash.Hash, +body: state.Entry, r: Tree.root(t)
) -> Tree.root(O.State.set(t, addr, body)):
  match t:
    case state.Void{}:
      Unit{}
    case state.Far{at}:
      Unit{}
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      Tree.sound.root(
        O.State.set(l, addr, body), State.set.in(l, addr, body, Unit{})
      )
    case state.Node{+k, +bit, +zero, +one}:
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      Tree.sound.root(
        O.State.set(n, addr, body), State.set.in(n, addr, body, r)
      )

# State.set leaves what a sound tree has at every other address.
def State.set.other(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  +other: hash.Hash,
  +nope: {False{} == hash.Hash.same(addr, other) : Bool},
  +s: Tree.sound(t)
) -> {
  O.State.get(O.State.set(t, addr, body), other)
  == O.State.get(t, other)
  : Got()
}:
  Tree.set.keep(
    t,
    O.State.set.go(state.Tree.near(t, addr), addr),
    addr,
    body,
    other,
    nope,
    State.set.go.is(state.Tree.near(t, addr), addr),
    s
  )

# And what an empty or sound one has.
def State.set.keep(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  +other: hash.Hash,
  +nope: {False{} == hash.Hash.same(addr, other) : Bool},
  r: Tree.root(t)
) -> {
  O.State.get(O.State.set(t, addr, body), other)
  == O.State.get(t, other)
  : Got()
}:
  match t:
    case state.Void{}:
      %nope : {state.Tree.get.if(body, _) == None{} : Got()}
      {==}
    case state.Far{at}:
      %nope : {state.Tree.get.if(body, _) == None{} : Got()}
      {==}
    case state.Leaf{+k, +a, +b}:
      State.set.other(state.Leaf{k, a, b}, addr, body, other, nope, Unit{})
    case state.Node{+k, +bit, +zero, +one}:
      State.set.other(state.Node{k, bit, zero, one}, addr, body, other, nope, r)

# The coin of what is at an address: none, if nothing is.
def Got.coin(e: Maybe<&2, state.Entry>) -> word.U64:
  match e:
    case None{}:
      word.U64.zero()
    case Some{e}:
      laws.Entry.coin(e)

# Whether a contract that waits is at an address.
def Got.busy(e: Maybe<&2, state.Entry>) -> Bool:
  match e:
    case Some{state.Busy{}}:
      True{}
    case _:
      False{}

# (x + y) + z is (x + z) + y.
def U64.add_swap(+x: word.U64, +y: word.U64, +z: word.U64) -> {
  word.U64.add(word.U64.add(x, y), z) == word.U64.add(word.U64.add(x, z), y)
  : word.U64
}:
  -N = word.U64
  -p = word.U64.add
  -l = p(p(x, y), z)
  %Equal.sym(N, p(p(x, z), y), p(x, p(z, y)), U64.add_assoc(x, z, y)) : {
    l == _ : N
  }
  %Equal.sym(N, p(z, y), p(y, z), U64.add_comm(z, y)) : {l == p(x, _) : N}
  U64.add_assoc(x, y, z)

# What is the same with h added is the same.
def U64.add_cancel(+x: word.U64, +y: word.U64, +h: word.U64) -> (
  {word.U64.add(x, h) == word.U64.add(y, h) : word.U64} ->
  {x == y : word.U64}
):
  -N = word.U64
  -p = word.U64.add
  -m = word.U64.sub
  e =>
    %U64.add_sub(y, h) : {x == _ : N}
    %e : {x == m(_, h) : N}
    Equal.sym(N, m(p(x, h), h), x, U64.add_sub(x, h))

# If x with h is y with h less c, x with c is y.
def U64.lower(+x: word.U64, +y: word.U64, +h: word.U64, +c: word.U64) -> (
  {word.U64.add(x, h) == word.U64.add(y, word.U64.sub(h, c)) : word.U64} ->
  {word.U64.add(x, c) == y : word.U64}
):
  -N = word.U64
  -p = word.U64.add
  +s = word.U64.sub(h, c)
  -l = p(p(x, c), h)
  e => U64.add_cancel(word.U64.add(x, c), y, h)((
    %U64.sub_add(h, c) : {l == p(y, _) : N}
    %U64.add_assoc(y, s, c) : {l == _ : N}
    %e : {l == p(_, c) : N}
    U64.add_swap(x, c, h)
  ))

# If x with h is y with h and c, x is y with c.
def U64.raise(+x: word.U64, +y: word.U64, +h: word.U64, +c: word.U64) -> (
  {word.U64.add(x, h) == word.U64.add(y, word.U64.add(h, c)) : word.U64} ->
  {x == word.U64.add(y, c) : word.U64}
):
  -N = word.U64
  -p = word.U64.add
  -l = p(x, h)
  e => U64.add_cancel(x, word.U64.add(y, c), h)((
    %U64.add_swap(y, h, c) : {l == _ : N}
    %Equal.sym(N, p(p(y, h), c), p(y, p(h, c)), U64.add_assoc(y, h, c)) : {
      l == _ : N
    }
    e
  ))

# The proof of Tree.coin_set.
# A Bool turned twice is itself.
def Bool.not.twice(b: Bool) -> {Bool.not(Bool.not(b)) == b : Bool}:
  match b:
    case True{}:
      {==}
    case False{}:
      {==}

# A leaf put beside `whole`, none of whose leaves has its bit `split`,
# adds its coin: nothing was at its address.
def Tree.new.coin(
  +whole: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  off: Tree.fits(
    whole, addr, split, Bool.not(hash.Hash.bit(addr, split))
  )
) -> {
  word.U64.add(
    laws.Tree.coin(
      state.Tree.set.new(
        whole,
        split,
        state.Leaf{state.New{}, addr, body},
        hash.Hash.bit(addr, split)
      )
    ),
    Got.coin(O.Tree.get(whole, addr))
  )
  == word.U64.add(laws.Tree.coin(whole), laws.Entry.coin(body))
  : word.U64
}:
  -N = word.U64
  -p = word.U64.add
  -l = {state.Leaf{state.New{}, addr, body} : state.Tree}
  +cw = laws.Tree.coin(whole)
  +cb = laws.Entry.coin(body)
  -C = {
    s => laws.Tree.coin(state.Tree.set.new(whole, split, l, s))
    : Bool -> word.U64
  }
  -side = hash.Hash.bit(addr, split)
  %Tree.get.none(
    whole,
    addr,
    split,
    addr,
    Bool.not(hash.Hash.bit(addr, split)),
    off,
    Bool.not.twice(hash.Hash.bit(addr, split))
  ) : {p(C(side), Got.coin(_)) == p(cw, cb) : N}
  Bool.case(
    hash.Hash.bit(addr, split),
    s => {p(C(s), word.U64.zero()) == p(cw, cb) : N},
    f => U64.add_zero(word.U64.add(cw, cb)),
    f => Equal.trans(
      N,
      p(p(cb, cw), word.U64.zero()),
      p(cb, cw),
      p(cw, cb),
      U64.add_zero(word.U64.add(cb, cw)),
      U64.add_comm(cb, cw)
    )
  )

# A set changes the coin of a sound tree by what it puts, less what was
# there: the split is that of addr and of the leaf it leads to.
def Tree.set.coin(
  +t: state.Tree,
  +split: Nat,
  +addr: hash.Hash,
  +body: state.Entry,
  +es: Leaf.splits(state.Tree.near(t, addr), addr, split),
  +s: Tree.sound(t)
) -> {
  word.U64.add(
    laws.Tree.coin(O.Tree.set(t, split, addr, body)),
    Got.coin(O.Tree.get(t, addr))
  )
  == word.U64.add(laws.Tree.coin(t), laws.Entry.coin(body))
  : word.U64
}:
  match t:
    case state.Void{}:
      -N = word.U64
      -p = word.U64.add
      -cb = laws.Entry.coin(body)
      -G = {p(cb, word.U64.zero()) == p(word.U64.zero(), cb) : N}
      Empty.absurd(G, s)
    case state.Far{at}:
      -N = word.U64
      -p = word.U64.add
      -cb = laws.Entry.coin(body)
      -G = {p(cb, word.U64.zero()) == p(word.U64.zero(), cb) : N}
      Empty.absurd(G, s)
    case state.Leaf{+k, +a, +b}:
      -N = word.U64
      -p = word.U64.add
      +l = {state.Leaf{k, a, b} : state.Tree}
      +cb = laws.Entry.coin(body)
      -G = {
        c => {
          p(cb, Got.coin(state.Tree.get.if(b, c))) == p(laws.Entry.coin(b), cb)
          : N
        }
        : Bool -> Data
      }
      Bool.case(
        Nat.is_eq(split, 256n),
        c => {
          p(
            laws.Tree.coin(O.Tree.set.end(l, split, addr, body, c)),
            Got.coin(O.Tree.get(l, addr))
          )
          == p(laws.Tree.coin(l), cb)
          : N
        },
        e =>
          %Hash.split.same(a, addr, split, es)(e) : G(
            hash.Hash.same(a, _)
          )
          %Hash.same.self(a) : G(_)
          U64.add_comm(cb, laws.Entry.coin(b))
        ,
        e => Tree.new.coin(
          l,
          split,
          addr,
          body,
          Tree.set.off(l, split, addr, es, Unit{}, e)
        )
      )
    case state.Node{+k, +bit, +zero, +one}:
      (lt, (sz, (so, parts))) = s
      -N = word.U64
      -p = word.U64.add
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      +z = O.Tree.set(zero, split, addr, body)
      +o = O.Tree.set(one, split, addr, body)
      +cb = laws.Entry.coin(body)
      +cz = laws.Tree.coin(zero)
      +co = laws.Tree.coin(one)
      +gz = Got.coin(O.Tree.get(zero, addr))
      +go = Got.coin(O.Tree.get(one, addr))
      -S = {
        b => w => {
          p(
            laws.Tree.coin(
              Tree.set.by(k, bit, zero, one, split, addr, body, b, w)
            ),
            Got.coin(
              state.Tree.get.go(Tree.near.by(zero, one, addr, w), addr)
            )
          )
          == p(p(cz, co), cb)
          : N
        }
        : Bool -> Bool -> Data
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => S(b)(hash.Hash.bit(addr, bit)),
        e => Bool.case(
          hash.Hash.bit(addr, bit),
          w => Leaf.splits(
            Tree.near.by(zero, one, addr, w), addr, split
          ) -> S(True{})(w),
          f => es => Equal.trans(
            N,
            p(p(cz, laws.Tree.coin(o)), go),
            p(cz, p(laws.Tree.coin(o), go)),
            p(p(cz, co), cb),
            U64.add_assoc(cz, laws.Tree.coin(o), go),
            Equal.trans(
              N,
              p(cz, p(laws.Tree.coin(o), go)),
              p(cz, p(co, cb)),
              p(p(cz, co), cb),
              Equal.cong(
                N,
                N,
                y => p(cz, y),
                p(laws.Tree.coin(o), go),
                p(co, cb),
                Tree.set.coin(one, split, addr, body, es, so)
              ),
              Equal.sym(
                N, p(p(cz, co), cb), p(cz, p(co, cb)), U64.add_assoc(cz, co, cb)
              )
            )
          ),
          f => es => Equal.trans(
            N,
            p(p(laws.Tree.coin(z), co), gz),
            p(p(laws.Tree.coin(z), gz), co),
            p(p(cz, co), cb),
            U64.add_swap(laws.Tree.coin(z), co, gz),
            Equal.trans(
              N,
              p(p(laws.Tree.coin(z), gz), co),
              p(p(cz, cb), co),
              p(p(cz, co), cb),
              Equal.cong(
                N,
                N,
                y => p(y, co),
                p(laws.Tree.coin(z), gz),
                p(cz, cb),
                Tree.set.coin(zero, split, addr, body, es, sz)
              ),
              U64.add_swap(cz, cb, co)
            )
          )
        )(es),
        e => Tree.new.coin(
          n,
          split,
          addr,
          body,
          Tree.set.off(n, split, addr, es, s, e)
        )
      )

# A set changes the coin of a state by what it puts, less what was
# there.
def Tree.coin_set(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  r: Tree.root(t)
) -> {
  word.U64.add(
    laws.Tree.coin(O.State.set(t, addr, body)),
    Got.coin(O.State.get(t, addr))
  )
  == word.U64.add(laws.Tree.coin(t), laws.Entry.coin(body))
  : word.U64
}:
  match t:
    case state.Void{}:
      U64.add_comm(laws.Entry.coin(body), word.U64.zero())
    case state.Far{at}:
      U64.add_comm(laws.Entry.coin(body), word.U64.zero())
    case state.Leaf{+k, +a, +b}:
      +l = {state.Leaf{k, a, b} : state.Tree}
      Tree.set.coin(
        l,
        O.State.set.go(state.Tree.near(l, addr), addr),
        addr,
        body,
        State.set.go.is(state.Tree.near(l, addr), addr),
        Unit{}
      )
    case state.Node{+k, +bit, +zero, +one}:
      +n = {state.Node{k, bit, zero, one} : state.Tree}
      Tree.set.coin(
        n,
        O.State.set.go(state.Tree.near(n, addr), addr),
        addr,
        body,
        State.set.go.is(state.Tree.near(n, addr), addr),
        r
      )

# The keyed map
# -------------

# The map with each leaf's address turned into its key.
def K(t: state.Tree) -> state.Tree:
  match t:
    case state.Void{}:
      state.Void{}
    case state.Far{at}:
      state.Void{}
    case state.Leaf{k, a, b}:
      state.Leaf{k, state.Hash.key(a), b}
    case state.Node{k, bit, zero, one}:
      state.Node{k, bit, K(zero), K(one)}

# It has the coin it had.
def K.coin(t: state.Tree) -> {laws.Tree.coin(K(t)) == laws.Tree.coin(t) : word.U64}:
  match t:
    case state.Void{}:
      {==}
    case state.Far{at}:
      {==}
    case state.Leaf{k, a, b}:
      {==}
    case state.Node{k, bit, +zero, +one}:
      -N = word.U64
      -p = word.U64.add
      +cz = laws.Tree.coin(zero)
      +co = laws.Tree.coin(one)
      +kz = laws.Tree.coin(K(zero))
      +ko = laws.Tree.coin(K(one))
      %K.coin(zero) : {p(kz, ko) == p(_, co) : N}
      %K.coin(one) : {p(kz, ko) == p(kz, _) : N}
      {==}

# A walk by a key goes the same way in it: the walks read no address.
def K.near(t: state.Tree, +key: hash.Hash) -> {
  K(state.Tree.near(t, key)) == state.Tree.near(K(t), key) : state.Tree
}:
  match t:
    case state.Void{}:
      {==}
    case state.Far{at}:
      {==}
    case state.Leaf{k, a, b}:
      {==}
    case state.Node{k, +bit, +zero, +one}:
      -T = state.Tree
      Bool.case(
        hash.Hash.bit(key, bit),
        c => {
          K(word.Bool.if(T, c, u => state.Tree.near(one, key), u => state.Tree.near(zero, key)))
          == word.Bool.if(T, c, u => state.Tree.near(K(one), key), u => state.Tree.near(K(zero), key))
          : T
        },
        e => K.near(one, key),
        e => K.near(zero, key)
      )

# A new leaf beside `whole`.
def K.new(
  +whole: state.Tree,
  +split: Nat,
  +key: hash.Hash,
  +addr: hash.Hash,
  +body: state.Entry,
  side: Bool,
  +ek: {state.Hash.key(addr) == key : hash.Hash}
) -> {
  K(state.Tree.set.new(whole, split, state.Leaf{state.New{}, addr, body}, side))
  == state.Tree.set.new(K(whole), split, state.Leaf{state.New{}, key, body}, side)
  : state.Tree
}:
  match side:
    case True{}:
      -T = state.Tree
      +kw = K(whole)
      %ek : {
        state.Node{state.New{}, split, kw, state.Leaf{state.New{}, state.Hash.key(addr), body}}
        == state.Node{state.New{}, split, kw, state.Leaf{state.New{}, _, body}}
        : T
      }
      {==}
    case False{}:
      -T = state.Tree
      +kw = K(whole)
      %ek : {
        state.Node{state.New{}, split, state.Leaf{state.New{}, state.Hash.key(addr), body}, kw}
        == state.Node{state.New{}, split, state.Leaf{state.New{}, _, body}, kw}
        : T
      }
      {==}

# The client's set on a tree is, on K's tree, the set of the key.
def K.set(
  t: state.Tree,
  +split: Nat,
  +key: hash.Hash,
  +addr: hash.Hash,
  +body: state.Entry,
  +ek: {state.Hash.key(addr) == key : hash.Hash}
) -> {
  K(state.Tree.set(t, split, key, addr, body)) == O.Tree.set(K(t), split, key, body)
  : state.Tree
}:
  match t:
    case state.Void{}:
      -T = state.Tree
      %ek : {
        state.Leaf{state.New{}, state.Hash.key(addr), body} == state.Leaf{state.New{}, _, body}
        : T
      }
      {==}
    case state.Far{at}:
      -T = state.Tree
      %ek : {
        state.Leaf{state.New{}, state.Hash.key(addr), body} == state.Leaf{state.New{}, _, body}
        : T
      }
      {==}
    case state.Leaf{+k, +a, +b}:
      -T = state.Tree
      +l = {state.Leaf{k, a, b} : T}
      Bool.case(
        Nat.is_eq(split, 256n),
        c => {
          K(state.Tree.set.end(l, split, key, addr, body, c))
          == O.Tree.set.end(K(l), split, key, body, c)
          : T
        },
        e => {==},
        e => K.new(l, split, key, addr, body, hash.Hash.bit(key, split), ek)
      )
    case state.Node{+k, +bit, +zero, +one}:
      -T = state.Tree
      +n = {state.Node{k, bit, zero, one} : T}
      +kz = K(zero)
      +ko = K(one)
      -sz = state.Tree.set(zero, split, key, addr, body)
      -so = state.Tree.set(one, split, key, addr, body)
      -oz = O.Tree.set(kz, split, key, body)
      -oo = O.Tree.set(ko, split, key, body)
      -same = Nat.is_eq(split, 256n)
      -G = {
        b => w => {
          K(state.Tree.set.if(k, bit, zero, one, split, key, addr, body, u => sz, u => so, b, w))
          == O.Tree.set.if(k, bit, kz, ko, split, key, body, u => oz, u => oo, b, w)
          : T
        }
        : Bool -> Bool -> Type
      }
      Bool.case(
        Nat.is_lt(bit, split),
        b => G(b)(hash.Hash.bit(key, bit)),
        e => Bool.case(
          hash.Hash.bit(key, bit),
          w => G(True{})(w),
          f =>
            %K.set(one, split, key, addr, body, ek) : {
              state.Node{state.New{}, bit, kz, K(so)} == state.Node{state.New{}, bit, kz, _} : T
            }
            {==}
          ,
          f =>
            %K.set(zero, split, key, addr, body, ek) : {
              state.Node{state.New{}, bit, K(sz), ko} == state.Node{state.New{}, bit, _, ko} : T
            }
            {==}
        ),
        e => K.new(n, split, key, addr, body, hash.Hash.bit(key, split), ek)
      )

# The split that State.set takes is the split of the keys, on K's leaf.
def K.go(near: state.Tree, +addr: hash.Hash) -> {
  state.State.set.go(near, addr, state.Hash.key(addr))
  == O.State.set.go(K(near), state.Hash.key(addr))
  : Nat
}:
  match near:
    case state.Void{}:
      {==}
    case state.Far{at}:
      {==}
    case state.Leaf{k, +a, b}:
      +ka = state.Hash.key(a)
      +kx = state.Hash.key(addr)
      Bool.case(
        hash.Hash.same(a, addr),
        c => {
          Bool.pick(Nat, c, 256n, state.Hash.split(ka, kx)) == state.Hash.split(ka, kx) : Nat
        },
        e =>
          %Hash.same.is(a, addr, e) : {
            256n == state.Hash.split(ka, state.Hash.key(_)) : Nat
          }
          Equal.flip(Nat, state.Hash.split(ka, ka), 256n, Hash.split.self(ka))
        ,
        e => {==}
      )
    case state.Node{k, bit, zero, one}:
      {==}

# State.set on a tree is, on K's tree, O.State.set of the key.
def K.state_set(+root: state.Tree, +addr: hash.Hash, +e: state.Entry) -> {
  K(state.State.set(root, addr, e)) == O.State.set(K(root), state.Hash.key(addr), e)
  : state.Tree
}:
  +key = state.Hash.key(addr)
  +near = state.Tree.near(root, key)
  +split = state.State.set.go(near, addr, key)
  -T = state.Tree
  -G = {
    s => {K(state.Tree.set(root, split, key, addr, e)) == O.Tree.set(K(root), s, key, e) : T}
    : Nat -> Type
  }
  %K.near(root, key) : G(O.State.set.go(_, key))
  %K.go(near, addr) : G(_)
  K.set(root, split, key, addr, e, {==})

# K's tree of a state that sets made is empty or sound.
def K.made(sets: List<&2, laws.Put>) -> Tree.root(K(laws.Tree.made(sets))):
  match sets:
    case Nil{}:
      Unit{}
    case laws.Put{+addr, +body} <> +rest:
      +t = laws.Tree.made(rest)
      -T = state.Tree
      -a = K(state.State.set(t, addr, body))
      -b = O.State.set(K(t), state.Hash.key(addr), body)
      %Equal.flip(T, a, b, K.state_set(t, addr, body)) : Tree.root(_)
      State.set.sound(K(t), state.Hash.key(addr), body, K.made(rest))

# What an address gives is what its key gives on K's tree, or the leaf's
# address and it share a key.
def K.get(leaf: state.Tree, +addr: hash.Hash) -> Or(
  laws.Keys.clash,
  {state.Tree.get.go(K(leaf), state.Hash.key(addr)) == state.Tree.get.go(leaf, addr) : Got()}
):
  match leaf:
    case state.Void{}:
      Inr{{==}}
    case state.Far{at}:
      Inr{{==}}
    case state.Leaf{k, +a, +b}:
      +ka = state.Hash.key(a)
      +kx = state.Hash.key(addr)
      -G = Got()
      -C = laws.Keys.clash
      -R = {
        x => y => Or(C, {state.Tree.get.if(b, x) == state.Tree.get.if(b, y) : G})
        : Bool -> Bool -> Type
      }
      Bool.case(
        hash.Hash.same(a, addr),
        c => R(hash.Hash.same(ka, kx))(c),
        e =>
          %Hash.same.is(a, addr, e) : R(hash.Hash.same(ka, state.Hash.key(_)))(True{})
          %Hash.same.self(ka) : R(_)(True{})
          Inr{{==}}
        ,
        e => Bool.case(
          hash.Hash.same(ka, kx),
          c => R(c)(False{}),
          f => Inl{(a, (addr, (Equal.flip(Bool, False{}, hash.Hash.same(a, addr), e), Hash.same.is(ka, kx, f))))},
          f => Inr{{==}}
        )
      )
    case state.Node{k, bit, zero, one}:
      Inr{{==}}

# What an address gives is what its key gives on K's tree, or two
# addresses share a key.
def S.get(+root: state.Tree, +x: hash.Hash) -> Or(
  laws.Keys.clash,
  {O.State.get(K(root), state.Hash.key(x)) == state.State.get(root, x) : Got()}
):
  +kx = state.Hash.key(x)
  -C = laws.Keys.clash
  %K.near(root, kx) : Or(
    C, {state.Tree.get.go(_, kx) == state.Tree.get.go(state.Tree.near(root, kx), x) : Got()}
  )
  K.get(state.Tree.near(root, kx), x)

# A set changes the coin of a state by what it puts, less what was there
# (Tree.coin_set on K's tree), given what the address gives there.
def S.coin.eq(
  +root: state.Tree,
  +addr: hash.Hash,
  +e: state.Entry,
  r: Tree.root(K(root)),
  g: {O.State.get(K(root), state.Hash.key(addr)) == state.State.get(root, addr) : Got()}
) -> {
  word.U64.add(
    laws.Tree.coin(state.State.set(root, addr, e)), Got.coin(state.State.get(root, addr))
  )
  == word.U64.add(laws.Tree.coin(root), laws.Entry.coin(e))
  : word.U64
}:
  -N = word.U64
  -T = state.Tree
  -p = word.U64.add
  +ka = state.Hash.key(addr)
  +s = state.State.set(root, addr, e)
  +os = O.State.set(K(root), ka, e)
  +go = O.State.get(K(root), ka)
  +ce = laws.Entry.coin(e)
  %g : {p(laws.Tree.coin(s), Got.coin(_)) == p(laws.Tree.coin(root), ce) : N}
  %K.coin(s) : {p(_, Got.coin(go)) == p(laws.Tree.coin(root), ce) : N}
  %Equal.flip(T, K(s), os, K.state_set(root, addr, e)) : {
    p(laws.Tree.coin(_), Got.coin(go)) == p(laws.Tree.coin(root), ce) : N
  }
  %K.coin(root) : {p(laws.Tree.coin(os), Got.coin(go)) == p(_, ce) : N}
  Tree.coin_set(K(root), ka, e, r)

def S.coin.of(
  +root: state.Tree,
  +addr: hash.Hash,
  +e: state.Entry,
  r: Tree.root(K(root)),
  o: Or(
    laws.Keys.clash,
    {O.State.get(K(root), state.Hash.key(addr)) == state.State.get(root, addr) : Got()}
  )
) -> Or(
  laws.Keys.clash,
  {
    word.U64.add(
      laws.Tree.coin(state.State.set(root, addr, e)), Got.coin(state.State.get(root, addr))
    )
    == word.U64.add(laws.Tree.coin(root), laws.Entry.coin(e))
    : word.U64
  }
):
  match o:
    case Inl{c}:
      Inl{c}
    case Inr{g}:
      Inr{S.coin.eq(root, addr, e, r, g)}

# The client's set changes the coin by what it puts, less what was there,
# or two addresses share a key.
def S.coin(+root: state.Tree, +addr: hash.Hash, +e: state.Entry, r: Tree.root(K(root))) -> Or(
  laws.Keys.clash,
  {
    word.U64.add(
      laws.Tree.coin(state.State.set(root, addr, e)), Got.coin(state.State.get(root, addr))
    )
    == word.U64.add(laws.Tree.coin(root), laws.Entry.coin(e))
    : word.U64
  }
):
  S.coin.of(root, addr, e, r, S.get(root, addr))

# A set leaves what was at another address of another key.
def S.other.eq(
  +root: state.Tree,
  +a: hash.Hash,
  +e: state.Entry,
  +x: hash.Hash,
  +nope: {False{} == hash.Hash.same(state.Hash.key(a), state.Hash.key(x)) : Bool},
  r: Tree.root(K(root)),
  g1: {
    O.State.get(K(state.State.set(root, a, e)), state.Hash.key(x))
    == state.State.get(state.State.set(root, a, e), x)
    : Got()
  },
  g0: {O.State.get(K(root), state.Hash.key(x)) == state.State.get(root, x) : Got()}
) -> {state.State.get(state.State.set(root, a, e), x) == state.State.get(root, x) : Got()}:
  -G = Got()
  -T = state.Tree
  +ka = state.Hash.key(a)
  +kx = state.Hash.key(x)
  +s = state.State.set(root, a, e)
  +os = O.State.set(K(root), ka, e)
  %g1 : {_ == state.State.get(root, x) : G}
  %g0 : {O.State.get(K(s), kx) == _ : G}
  %Equal.flip(T, K(s), os, K.state_set(root, a, e)) : {
    O.State.get(_, kx) == O.State.get(K(root), kx) : G
  }
  State.set.keep(K(root), ka, e, kx, nope, r)

def S.other.of(
  +root: state.Tree,
  +a: hash.Hash,
  +e: state.Entry,
  +x: hash.Hash,
  +nope: {False{} == hash.Hash.same(state.Hash.key(a), state.Hash.key(x)) : Bool},
  r: Tree.root(K(root)),
  o1: Or(
    laws.Keys.clash,
    {
      O.State.get(K(state.State.set(root, a, e)), state.Hash.key(x))
      == state.State.get(state.State.set(root, a, e), x)
      : Got()
    }
  ),
  o0: Or(
    laws.Keys.clash,
    {O.State.get(K(root), state.Hash.key(x)) == state.State.get(root, x) : Got()}
  )
) -> Or(
  laws.Keys.clash,
  {state.State.get(state.State.set(root, a, e), x) == state.State.get(root, x) : Got()}
):
  match o1 o0:
    case Inl{c} o0:
      Inl{c}
    case Inr{g1} Inl{c}:
      Inl{c}
    case Inr{g1} Inr{g0}:
      Inr{S.other.eq(root, a, e, x, nope, r, g1, g0)}

# A set at a leaves what another address x has, or two addresses share a
# key.
def S.other(
  +root: state.Tree,
  +a: hash.Hash,
  +e: state.Entry,
  +x: hash.Hash,
  +nope: {False{} == hash.Hash.same(a, x) : Bool},
  r: Tree.root(K(root))
) -> Or(
  laws.Keys.clash,
  {state.State.get(state.State.set(root, a, e), x) == state.State.get(root, x) : Got()}
):
  +ka = state.Hash.key(a)
  +kx = state.Hash.key(x)
  -C = laws.Keys.clash
  -G = Got()
  -R = {state.State.get(state.State.set(root, a, e), x) == state.State.get(root, x) : G}
  Bool.case(
    hash.Hash.same(ka, kx),
    c => {False{} == hash.Hash.same(a, x) : Bool} -> Or(C, R),
    f => n => Inl{(a, (x, (Equal.flip(Bool, False{}, hash.Hash.same(a, x), n), Hash.same.is(ka, kx, f))))},
    f => n => S.other.of(root, a, e, x, f, r, S.get(state.State.set(root, a, e), x), S.get(root, x))
  )(nope)

# What is set at an address is got there.
def S.hit.eq(
  +root: state.Tree,
  +a: hash.Hash,
  +e: state.Entry,
  g: {
    O.State.get(K(state.State.set(root, a, e)), state.Hash.key(a))
    == state.State.get(state.State.set(root, a, e), a)
    : Got()
  }
) -> {state.State.get(state.State.set(root, a, e), a) == Some{e} : Got()}:
  -G = Got()
  -T = state.Tree
  +ka = state.Hash.key(a)
  +s = state.State.set(root, a, e)
  +kr = K(root)
  +os = O.State.set(kr, ka, e)
  +split = O.State.set.go(state.Tree.near(kr, ka), ka)
  %g : {_ == Some{e} : G}
  %Equal.flip(T, K(s), os, K.state_set(root, a, e)) : {O.State.get(_, ka) == Some{e} : G}
  Tree.set.read(kr, split, ka, e, State.set.hit(state.Tree.near(kr, ka), ka))

def S.hit.of(
  +root: state.Tree,
  +a: hash.Hash,
  +e: state.Entry,
  o: Or(
    laws.Keys.clash,
    {
      O.State.get(K(state.State.set(root, a, e)), state.Hash.key(a))
      == state.State.get(state.State.set(root, a, e), a)
      : Got()
    }
  )
) -> Or(laws.Keys.clash, {state.State.get(state.State.set(root, a, e), a) == Some{e} : Got()}):
  match o:
    case Inl{c}:
      Inl{c}
    case Inr{g}:
      Inr{S.hit.eq(root, a, e, g)}

def S.hit(+root: state.Tree, +a: hash.Hash, +e: state.Entry) ->
  Or(laws.Keys.clash, {state.State.get(state.State.set(root, a, e), a) == Some{e} : Got()}):
  S.hit.of(root, a, e, S.get(state.State.set(root, a, e), a))

# A set keeps K's tree empty or sound.
def S.sound(+root: state.Tree, +a: hash.Hash, +e: state.Entry, r: Tree.root(K(root))) ->
  Tree.root(K(state.State.set(root, a, e))):
  -T = state.Tree
  -x = K(state.State.set(root, a, e))
  -y = O.State.set(K(root), state.Hash.key(a), e)
  %Equal.flip(T, x, y, K.state_set(root, a, e)) : Tree.root(_)
  State.set.sound(K(root), state.Hash.key(a), e, r)

# A run's steps and what they keep
# --------------------------------

def Exec.Out() -> Type:
  Result<&2, &2, exec.Stop, exec.Exec>

# What is said of a state and of the mains waiting.
def Exec.Q() -> Type:
  state.Tree -> List<&2, exec.Call> -> Type

# q holds of the run x; q holds of the run that r ended with, if it did.
def Exec.at(q: Exec.Q(), +x: exec.Exec) -> Type:
  q(exec.Exec.tree(x))(exec.Exec.calls(x))

def Exec.all(r: Exec.Out(), q: Exec.Q()) -> Type:
  match r:
    case Fail{w}:
      Unit
    case Done{x}:
      Exec.at(q, x)

# If p holds of what a step gave, and q of what the next gives from any
# run that p holds of, q holds of the two steps.
def Exec.bind_all(
  m: Exec.Out(),
  -f: exec.Exec -> Exec.Out(),
  -p: Exec.Q(),
  -q: Exec.Q()
) -> (
  Exec.all(m, p) ->
  (@x: exec.Exec -> Exec.at(p, x) -> Exec.all(f(x), q)) ->
  Exec.all(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, m, f), q)
):
  match m:
    case Fail{w}:
      a => h => Unit{}
    case Done{x}:
      a => h => h(x)(a)

# What holds of x holds of the step that gives x or fails.
def Exec.pick_all(c: Bool, -x: exec.Exec, -w: exec.Stop, -q: Exec.Q()) -> (
  Exec.at(q, x) ->
  Exec.all(Bool.pick(Exec.Out(), c, Done{x}, Fail{w}), q)
):
  match c:
    case False{}:
      a => Unit{}
    case True{}:
      a => a

# A run whose heat alone changes keeps its state and its calls.
def Exec.heat_at(e: exec.Exec, -h: nanobend.Heat, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.at(q, exec.Exec.heat.put(e, h))
):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

# So does paying work.
def Exec.pay_all(+e: exec.Exec, +work: Nat, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.pay(e, work), q)
):
  +left = exec.Exec.work(e)
  -h = nanobend.Heat.left.put(exec.Exec.heat(e), Nat.sub(left, work))
  -x = exec.Exec.left(e, Nat.sub(left, work))
  a => Exec.pick_all(Nat.is_le(work, left), x, exec.Why{"out of work"}, q)(Exec.heat_at(e, h, q)(a))

# So do a value given, cells born, the end of a call.
def Exec.give_at(e: exec.Exec, -v: nanobend.Val, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.at(q, exec.Exec.give(e, v))
):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

def Exec.born_at(+e: exec.Exec, -more: Nat, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.at(q, exec.Exec.born(e, more))
):
  Exec.heat_at(e, nanobend.Heat.hand(exec.Exec.heat(e), more), q)

def Exec.call_end_at(e: exec.Exec, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.at(q, exec.Exec.call.end(e))
):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

def Exec.answer_at(e: exec.Exec, -numbs: List<&2, word.U64>, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.at(q, exec.Exec.answer(e, numbs))
):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

# So does a function's run.
def Exec.run_go_all(e: exec.Exec, r: Result<&2, &2, nanobend.Ran, nanobend.Run>, -then: exec.Then, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.run.go(e, r, then), q)
):
  match e r:
    case exec.Exec{_, _, _, _, _, _, _, _, _} Fail{nanobend.End{w}}:
      a => Unit{}
    case exec.Exec{_, _, _, _, _, _, _, _, _} Fail{nanobend.Has{v, h}}:
      a => Unit{}
    case exec.Exec{_, _, _, _, _, _, _, _, _} Fail{nanobend.Tired{s, ks}}:
      a => Unit{}
    case exec.Exec{_, _, _, _, _, _, _, _, _} Fail{nanobend.Miss{at, t, s, ks, mg, mf}}:
      a => Unit{}
    case exec.Exec{_, _, _, _, _, _, _, _, _} Done{nanobend.Run{g, h}}:
      a => a

def Exec.run_all(+e: exec.Exec, f: nanobend.Fun, arg: nanobend.Val, -then: exec.Then, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.run(e, f, arg, then), q)
):
  Exec.run_go_all(e, nanobend.Fun.call(f, arg, exec.Exec.heat(e)), then, q)

# What follows a main's run (not an Inst's).
def Then.main(t: exec.Then) -> Type:
  match t:
    case exec.ThenInst{addr, coin, main}:
      Empty
    case exec.ThenCall{}:
      Unit
    case exec.ThenFirst{}:
      Unit

# The end of a main's call keeps what its run kept.
def Exec.after_all(r: Exec.Out(), then: exec.Then, -q: Exec.Q(), m: Then.main(then)) -> (
  Exec.all(r, q) -> Exec.all(exec.Exec.after(r, then), q)
):
  match then:
    case exec.ThenInst{addr, coin, main}:
      a => Empty.absurd(Exec.all(exec.Exec.after(r, exec.ThenInst{addr, coin, main}), q), m)
    case exec.ThenCall{}:
      -E = exec.Exec
      -O = Exec.Out()
      -end = {x => Result.pure(&2, &2, exec.Stop, E, exec.Exec.call.end(x)) : E -> O}
      a => Exec.bind_all(r, end, q, q)(a)(z => c => Exec.call_end_at(z, q)(c))
    case exec.ThenFirst{}:
      -E = exec.Exec
      -O = Exec.Out()
      -end = {x => Result.pure(&2, &2, exec.Stop, E, exec.Exec.call.end(x)) : E -> O}
      a => Exec.bind_all(r, end, q, q)(a)(z => c => Exec.call_end_at(z, q)(c))

# So does the call of the main that waits last.
def Exec.call_all(+e: exec.Exec, +then: exec.Then, -q: Exec.Q(), m: Then.main(then)) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.call(e, then), q)
):
  -E = exec.Exec
  -O = Exec.Out()
  -go = {x => exec.Exec.after(exec.Exec.call.go(x, then), then) : E -> O}
  a => Exec.bind_all(exec.Exec.pay(e, exec.WORK_CALL()), go, q, q)(
    Exec.pay_all(e, exec.WORK_CALL(), q)(a)
  )(
    +x => b =>
    +y = exec.Exec.born(x, exec.CALL_CELLS())
    Exec.after_all(exec.Exec.call.go(x, then), then, q, m)(
      Exec.run_all(y, exec.Exec.call.code(x), exec.Exec.call.arg(x), then, q)(
        Exec.born_at(x, exec.CALL_CELLS(), q)(b)
      )
    )
  )

# So does a check, and a failure's why said again.
def Exec.must_all(-e: exec.Exec, ok: Bool, -why: String, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.must(e, ok, why), q)
):
  Exec.pick_all(ok, e, exec.Why{why}, q)

def Exec.why_all(-what: String, r: Exec.Out(), -q: Exec.Q()) -> (
  Exec.all(r, q) -> Exec.all(exec.Exec.why(what, r), q)
):
  match r:
    case Fail{exec.Why{w}}:
      a => Unit{}
    case Fail{exec.Lack{at, t}}:
      a => Unit{}
    case Fail{exec.Stall{at, t, ran, x, then}}:
      a => Unit{}
    case Fail{exec.Want{at, key}}:
      a => Unit{}
    case Fail{exec.Lack{at, lt}}:
      a => Unit{}
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      a => Unit{}
    case Fail{exec.Hold{at, hw, ht}}:
      a => Unit{}
    case Fail{exec.Wants{at, k}}:
      a => Unit{}
    case Done{e}:
      a => a

# So does paying work for many numbers.
def Exec.pay_many_all(+e: exec.Exec, +price: Nat, +many: Nat, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.pay.many(e, price, many), q)
):
  -O = Exec.Out()
  +work = Nat.mul(many, price)
  -pay = {u => exec.Exec.pay(e, work) : Unit -> O}
  -not = {u => Fail{exec.Why{"out of work"}} : Unit -> O}
  -P = {r => Exec.all(r, q) : O -> Type}
  +c = Nat.is_le(many, Nat.div(exec.Exec.work(e), price))
  a => Bool.if_both(O, c, pay, not, P, Exec.pay_all(e, work, q)(a), Unit{})

# So does Defn: a file kept or not.
def Exec.defn_end_all(
  e: exec.Exec,
  -many: Nat,
  kept: Result<&2, &2, String, vm.Vm>,
  -q: Exec.Q()
) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.defn.end(e, many, kept), q)
):
  match e kept:
    case exec.Exec{_, _, _, _, _, _, _, _, _} Fail{w}:
      a => Unit{}
    case exec.Exec{_, _, _, _, _, _, _, _, _} Done{b}:
      a => a

def Exec.defn_go_all(
  e: exec.Exec,
  numbs: List<&2, word.U64>,
  -many: Nat,
  -q: Exec.Q()
) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.defn.go(e, numbs, many), q)
):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      -E = exec.Exec
      x = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : E}
      text = exec.Bytes.text(exec.Data.bytes(numbs, bytes.BNil{}))
      Exec.defn_end_all(x, many, vm.Vm.keep(book, text), q)

# A step that reads a value in memory: what holds of the step holds of it.
def Exec.near_val_all(r: Result<&2, &2, exec.Stop, Unit>, -k: Unit -> Exec.Out(), -q: Exec.Q()) -> (
  Exec.all(k(Unit{}), q) -> Exec.all(Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, r, k), q)
):
  match r:
    case Fail{s}:
      a => Unit{}
    case Done{Unit{}}:
      a => a

def Exec.defn_near_all(+e: exec.Exec, code: nanobend.Val, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.defn.near(e, code), q)
):
  -E = exec.Exec
  -O = Exec.Out()
  +numbs = exec.Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  -go = {x => exec.Exec.defn.go(x, numbs, many) : E -> O}
  +each = Nat.mul(8n, nanobend.REACH_BYTE())
  -pm = {x => exec.Exec.pay.many(x, each, many) : E -> O}
  -rest = {x => Result.bind(&2, &2, exec.Stop, E, E, pm(x), go) : E -> O}
  +work = nanobend.REACH_WORK()
  a => Exec.bind_all(exec.Exec.pay(e, work), rest, q, q)(Exec.pay_all(e, work, q)(a))(
    +x => b => Exec.bind_all(exec.Exec.pay.many(x, each, many), go, q, q)(
      Exec.pay_many_all(x, each, many, q)(b)
    )(
      y => c => Exec.defn_go_all(y, numbs, many, q)(c)
    )
  )

def Exec.defn_all(+e: exec.Exec, +code: nanobend.Val, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.defn(e, code), q)
):
  -k = {u => exec.Exec.defn.near(e, code) : Unit -> Exec.Out()}
  a => Exec.near_val_all(exec.Val.near(code), k, q)(Exec.defn_near_all(e, code, q)(a))

# So does Hash.
def Exec.hash_near_all(+e: exec.Exec, data: nanobend.Val, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.hash.near(e, data), q)
):
  -E = exec.Exec
  -O = Exec.Out()
  +numbs = exec.Data.numbs(data)
  +many = List.length(&2, word.U64, numbs)
  -h = exec.Hash.numbs(hash.Hash.of(exec.Data.bytes(numbs, bytes.BNil{})))
  -gv = {x => Result.pure(&2, &2, exec.Stop, E, exec.Exec.answer(x, h)) : E -> O}
  +each = exec.WORK_HASH()
  a => Exec.bind_all(exec.Exec.pay.many(e, each, many), gv, q, q)(
    Exec.pay_many_all(e, each, many, q)(a)
  )(
    x => b => Exec.answer_at(x, h, q)(b)
  )

def Exec.hash_all(+e: exec.Exec, +data: nanobend.Val, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.hash(e, data), q)
):
  -k = {u => exec.Exec.hash.near(e, data) : Unit -> Exec.Out()}
  a => Exec.near_val_all(exec.Val.near(data), k, q)(Exec.hash_near_all(e, data, q)(a))

# So does a walk of the map, and a read of an entry.
def Exec.walk_end_all(+e: exec.Exec, +more: Nat, t: nanobend.Toll, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.walk.end(e, more, t), q)
):
  match t:
    case nanobend.Toll{+work, +seen}:
      -h = nanobend.Heat.seen.put(exec.Exec.heat(e), seen)
      +x = exec.Exec.heat.put(e, nanobend.Heat.seen.put(exec.Exec.heat(e), seen))
      a => Exec.pay_all(x, Nat.add(work, more), q)(Exec.heat_at(e, h, q)(a))

def Exec.walk_all(+e: exec.Exec, +more: Nat, reads: List<&2, Nat>, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.walk(e, more, reads), q)
):
  +seen = nanobend.Heat.seen(exec.Exec.heat(e))
  Exec.walk_end_all(e, more, nanobend.Seen.reads(reads, seen, 0n), q)

# A walk that waits for a cell is a Fail: what holds of the walk holds of it.
def Exec.near_all(-key: hash.Hash, far: Maybe<&2, Nat>, -go: Unit -> Exec.Out(), -q: Exec.Q()) -> (
  Exec.all(go(Unit{}), q) -> Exec.all(exec.Exec.near.if(key, far, go), q)
):
  match far:
    case None{}:
      a => a
    case Some{at}:
      a => Unit{}

def Exec.get_all(+e: exec.Exec, +addr: hash.Hash, -q: Exec.Q()) -> (
  Exec.at(q, e) -> Exec.all(exec.Exec.get(e, addr), q)
):
  -O = Exec.Out()
  +root = exec.Exec.tree(e)
  +reads = state.State.get.reads(root, addr)
  +more = exec.Walk.work(state.State.get.met(root, addr), 1n)
  +key = state.Hash.key(addr)
  -go = {u => exec.Exec.walk(e, more, reads) : Unit -> O}
  a => Exec.near_all(key, state.Tree.wants(root, key), go, q)(Exec.walk_all(e, more, reads, q)(a))

# The run after a set: its state is the set's, its calls the run's.
def Exec.root_at(x: exec.Exec, -c: Nat, -s: state.Tree, -q: Exec.Q()) -> (
  q(s)(exec.Exec.calls(x)) -> Exec.at(q, exec.Exec.root(exec.Exec.born(x, c), s))
):
  match x:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

# A put leaves the state that State.set makes, and the calls.
def Exec.put_all(+e: exec.Exec, +addr: hash.Hash, +entry: state.Entry, -q: Exec.Q()) -> (
  q(state.State.set(exec.Exec.tree(e), addr, entry))(exec.Exec.calls(e)) ->
  Exec.all(exec.Exec.put(e, addr, entry), q)
):
  +root = exec.Exec.tree(e)
  -E = exec.Exec
  -O = Exec.Out()
  -s = state.State.set(root, addr, entry)
  -c = state.State.set.cells(root, addr, entry)
  -ret = {x => Result.pure(&2, &2, exec.Stop, E, exec.Exec.root(exec.Exec.born(x, c), s)) : E -> O}
  -p = {t => w => q(s)(w) : Exec.Q()}
  +reads = state.State.set.reads(root, addr)
  +more = exec.Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  +key = state.Hash.key(addr)
  -go = {u => Result.bind(&2, &2, exec.Stop, E, E, exec.Exec.walk(e, more, reads), ret) : Unit -> O}
  a => Exec.near_all(key, state.Tree.wants(root, key), go, q)(
    Exec.bind_all(exec.Exec.walk(e, more, reads), ret, p, q)(Exec.walk_all(e, more, reads, p)(a))(
      x => b => Exec.root_at(x, c, s, q)(b)
    )
  )

# The coin of a run
# -----------------

# The coin that the mains waiting hold, but the last: the body's own
# holds none of its own (its account's is in the state).
def Calls.coin(wait: List<&2, exec.Call>) -> word.U64:
  match wait:
    case Nil{}:
      word.U64.zero()
    case c <> Nil{}:
      word.U64.zero()
    case exec.Call{self, from, n, coin, stat} <> rest:
      word.U64.add(coin, Calls.coin(rest))

# a is not the address of any main waiting, but the last.
def Calls.apart(+a: hash.Hash, wait: List<&2, exec.Call>) -> Type:
  match wait:
    case Nil{}:
      Unit
    case c <> Nil{}:
      Unit
    case exec.Call{self, from, n, coin, stat} <> rest:
      {hash.Hash.same(a, self) == False{} : Bool} & Calls.apart(a, rest)

# Each main waiting, but the last, has Busy at its address in the state,
# and no two of them are of one address.
def Calls.busy(+t: state.Tree, wait: List<&2, exec.Call>) -> Type:
  match wait:
    case Nil{}:
      Unit
    case c <> Nil{}:
      Unit
    case exec.Call{+self, from, n, coin, stat} <> +rest:
      -Got = Maybe<&2, state.Entry>
      -here = {state.State.get(t, self) == Some{state.Busy{}} : Got}
      here & (Calls.apart(self, rest) & Calls.busy(t, rest))

# There is a main waiting.
def Calls.some(wait: List<&2, exec.Call>) -> Type:
  match wait:
    case Nil{}:
      Empty
    case c <> rest:
      Unit

# A pair, opened; an Or, used.
def Pair.open(-A: Type, -B: Type, -R: Type, p: A & B, k: A -> B -> R) -> R:
  (a, b) = p
  k(a)(b)

def Or.use(-A: Type, -B: Type, -R: Type, o: Or(A, B), l: A -> R, r: B -> R) -> R:
  match o:
    case Inl{a}:
      l(a)
    case Inr{b}:
      r(b)

# Two Or of one left: the left, or both rights.
def Or.pair(-C: Type, -A: Type, -B: Type, x: Or(C, A), y: Or(C, B)) -> Or(C, A & B):
  match x y:
    case Inl{c} y:
      Inl{c}
    case Inr{a} Inl{c}:
      Inl{c}
    case Inr{a} Inr{b}:
      Inr{(a, b)}

# What a run keeps, unless two addresses share a key: K's tree of its state
# is empty or sound, its waiting mains are Busy there, and the coin of the
# state and of those mains is k.
def Run.good(k: word.U64) -> Exec.Q():
  +t => +w =>
    -coin = word.U64.add(laws.Tree.coin(t), Calls.coin(w))
    Or(laws.Keys.clash, (Tree.root(K(t)) & Calls.busy(t, w)) & {coin == k : word.U64})

# The same, with c of that coin on its way: taken, and not given yet;
# and a main waits.
def Run.low(k: word.U64, c: word.U64) -> Exec.Q():
  +t => +w =>
    -coin = word.U64.add(laws.Tree.coin(t), Calls.coin(w))
    -kept = Tree.root(K(t)) & Calls.busy(t, w)
    Or(laws.Keys.clash, (kept & {word.U64.add(coin, c) == k : word.U64}) & Calls.some(w))

# The parts of what a run keeps: what follows from them follows, and from
# a clash.
def Run.open(
  -k: word.U64,
  -t: state.Tree,
  -w: List<&2, exec.Call>,
  -R: Type,
  a: Run.good(k)(t)(w)
) -> (
  (laws.Keys.clash -> R) ->
  (
    Tree.root(K(t)) ->
    Calls.busy(t, w) ->
    {word.U64.add(laws.Tree.coin(t), Calls.coin(w)) == k : word.U64} ->
    R
  ) ->
  R
):
  match a:
    case Inl{c}:
      o => f => o(c)
    case Inr{g}:
      ((m, b), e) = g
      o => f => f(m)(b)(e)

def Run.open_low(
  -k: word.U64,
  -c: word.U64,
  -t: state.Tree,
  -w: List<&2, exec.Call>,
  -R: Type,
  a: Run.low(k, c)(t)(w)
) -> (
  (laws.Keys.clash -> R) ->
  (
    Tree.root(K(t)) ->
    Calls.busy(t, w) ->
    {word.U64.add(word.U64.add(laws.Tree.coin(t), Calls.coin(w)), c) == k : word.U64} ->
    Calls.some(w) ->
    R
  ) ->
  R
):
  match a:
    case Inl{x}:
      o => f => o(x)
    case Inr{g}:
      (((m, b), e), s) = g
      o => f => f(m)(b)(e)(s)

# An address that holds no waiting contract is not the address s of one;
# c is whether Hash.same says they are the same.
def Hash.apart_if(c: Bool, +a: hash.Hash, +s: hash.Hash, -t: state.Tree) -> (
  {hash.Hash.same(a, s) == c : Bool} ->
  {state.State.get(t, s) == Some{state.Busy{}} : Maybe<&2, state.Entry>} ->
  {Got.busy(state.State.get(t, a)) == False{} : Bool} ->
  {hash.Hash.same(a, s) == False{} : Bool}
):
  match c:
    case False{}:
      e => f => g => e
    case True{}:
      -H = hash.Hash
      -M = Maybe<&2, state.Entry>
      -G = {hash.Hash.same(a, s) == False{} : Bool}
      -busy = {Some{state.Busy{}} : M}
      -at = {x => Got.busy(state.State.get(t, x)) : H -> Bool}
      e => f => g => Empty.absurd(G, Bool.clash((
        %g : {_ == True{} : Bool}
        %Equal.sym(H, a, s, Hash.same.is(
          a, s, Equal.sym(Bool, hash.Hash.same(a, s), True{}, e)
        )) : {at(_) == True{} : Bool}
        %Equal.sym(M, state.State.get(t, s), busy, f) : {
          Got.busy(_) == True{} : Bool
        }
        {==}
      )))

# A set at an address that is none of the waiting contracts' leaves each
# of them Busy, or two addresses share a key.
def Calls.busy_keep(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  wait: List<&2, exec.Call>,
  +s: Tree.root(K(t))
) -> (
  Calls.apart(addr, wait) ->
  Calls.busy(t, wait) ->
  Or(laws.Keys.clash, Calls.busy(state.State.set(t, addr, body), wait))
):
  match wait:
    case Nil{}:
      x => y => Inr{Unit{}}
    case c <> Nil{}:
      x => y => Inr{Unit{}}
    case exec.Call{+self, from, n, coin, stat} <> +d <> +more:
      -C = laws.Keys.clash
      -M = Maybe<&2, state.Entry>
      -u = state.State.set(t, addr, body)
      -busy = {Some{state.Busy{}} : M}
      -D = {hash.Hash.same(addr, self) == False{} : Bool}
      -E = Calls.apart(addr, d <> more)
      -H = {state.State.get(t, self) == busy : M}
      -A = Calls.apart(self, d <> more)
      -B = Calls.busy(t, d <> more)
      -B2 = Calls.busy(u, d <> more)
      -N = {state.State.get(u, self) == busy : M}
      -G = Or(C, N & (A & B2))
      -was = state.State.get(t, self)
      -now = state.State.get(u, self)
      x => y => Pair.open(D, E, G, x, f => g =>
        Pair.open(H, A & B, G, y, h => r =>
          Pair.open(A, B, G, r, ap => bu =>
            -same = hash.Hash.same(addr, self)
            no = Equal.sym(Bool, same, False{}, f)
            Or.use(C, {now == was : M}, G, S.other(t, addr, body, self, no, s), c => Inl{c}, k =>
              Or.use(C, B2, G, Calls.busy_keep(t, addr, body, d <> more, s)(g)(bu), c => Inl{c}, bu2 =>
                Inr{(
                  (
                    %Equal.sym(M, now, was, k) : {_ == busy : M}
                    h
                  ),
                  (ap, bu2)
                )}
              )
            )
          )
        )
      )

# An address that holds no waiting contract is none of theirs (said
# twice), and they are still Busy.
def Calls.idle(+t: state.Tree, +addr: hash.Hash, wait: List<&2, exec.Call>) -> (
  {Got.busy(state.State.get(t, addr)) == False{} : Bool} ->
  Calls.busy(t, wait) ->
  Calls.apart(addr, wait) & (Calls.apart(addr, wait) & Calls.busy(t, wait))
):
  match wait:
    case Nil{}:
      i => b => (Unit{}, (Unit{}, Unit{}))
    case c <> Nil{}:
      i => b => (Unit{}, (Unit{}, Unit{}))
    case exec.Call{+self, +from, +n, +coin, +stat} <> +d <> +more:
      -M = Maybe<&2, state.Entry>
      -L = List<&2, exec.Call>
      -busy = {Some{state.Busy{}} : M}
      -H = {state.State.get(t, self) == busy : M}
      -A = Calls.apart(self, d <> more)
      -B = Calls.busy(t, d <> more)
      -P = Calls.apart(addr, d <> more)
      -w = {exec.Call{self, from, n, coin, stat} <> d <> more : L}
      -G = Calls.apart(addr, w) & (Calls.apart(addr, w) & Calls.busy(t, w))
      +same = hash.Hash.same(addr, self)
      +i => b => Pair.open(H, A & B, G, b, +h => r =>
        Pair.open(A, B, G, r, ap => bu =>
          Pair.open(P, P & B, G, Calls.idle(t, addr, d <> more)(i)(bu), p1 => q =>
            Pair.open(P, B, G, q, p2 => bu2 =>
              +no = Hash.apart_if(same, addr, self, t)({==})(h)(i)
              ((no, p1), ((no, p2), (h, (ap, bu2))))
            )
          )
        )
      )

# What a set leaves, at addr in the state t with the calls w: K's tree is
# still empty or sound, the waiting contracts are still Busy, its coin is
# what it was, more what is put, less what was there, and what was put is
# got there.
def Run.Set(
  t: state.Tree,
  addr: hash.Hash,
  body: state.Entry,
  w: List<&2, exec.Call>,
  R: Type
) -> Type:
  -u = state.State.set(t, addr, body)
  -was = Got.coin(state.State.get(t, addr))
  -new = word.U64.add(laws.Tree.coin(t), laws.Entry.coin(body))
  -M = Maybe<&2, state.Entry>
  (
    Tree.root(K(u)) ->
    Calls.busy(u, w) ->
    {word.U64.add(laws.Tree.coin(u), was) == new : word.U64} ->
    {state.State.get(u, addr) == Some{body} : M} ->
    R
  )

# The coin a set leaves, and what it leaves at its address.
def Set.ce(t: state.Tree, addr: hash.Hash, body: state.Entry) -> Type:
  -u = state.State.set(t, addr, body)
  {
    word.U64.add(laws.Tree.coin(u), Got.coin(state.State.get(t, addr)))
    == word.U64.add(laws.Tree.coin(t), laws.Entry.coin(body))
    : word.U64
  }

def Set.rd(t: state.Tree, addr: hash.Hash, body: state.Entry) -> Type:
  {state.State.get(state.State.set(t, addr, body), addr) == Some{body} : Got()}

# A set, at an address that is none of the waiting contracts': what follows
# from what it leaves follows, and from a clash.
def Run.set(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  +wait: List<&2, exec.Call>,
  -R: Type,
  +m: Tree.root(K(t))
) -> (
  Calls.apart(addr, wait) ->
  Calls.busy(t, wait) ->
  (laws.Keys.clash -> R) ->
  Run.Set(t, addr, body, wait, R) ->
  R
):
  -C = laws.Keys.clash
  -Bu = Calls.busy(state.State.set(t, addr, body), wait)
  -Ce = Set.ce(t, addr, body)
  -Rd = Set.rd(t, addr, body)
  -T = Bu & (Ce & Rd)
  x => y => o => f =>
    Or.use(C, T, R, Or.pair(C, Bu, Ce & Rd, Calls.busy_keep(t, addr, body, wait, m)(x)(y),
      Or.pair(C, Ce, Rd, S.coin(t, addr, body, m), S.hit(t, addr, body))), o, z =>
        Pair.open(Bu, Ce & Rd, R, z, bb => cr =>
          Pair.open(Ce, Rd, R, cr, ce => rd =>
            f(S.sound(t, addr, body, m))(bb)(ce)(rd)
          )
        )
    )

# A set at an address that holds no waiting contract: the same follows,
# and the address is none of theirs.
def Run.set_idle(
  +t: state.Tree,
  +addr: hash.Hash,
  +body: state.Entry,
  +wait: List<&2, exec.Call>,
  -R: Type,
  +m: Tree.root(K(t))
) -> (
  {Got.busy(state.State.get(t, addr)) == False{} : Bool} ->
  Calls.busy(t, wait) ->
  (laws.Keys.clash -> R) ->
  (Calls.apart(addr, wait) -> Run.Set(t, addr, body, wait, R)) ->
  R
):
  -A = Calls.apart(addr, wait)
  -B = Calls.busy(t, wait)
  i => b => o => f => Pair.open(A, A & B, R, Calls.idle(t, addr, wait)(i)(b), a1 => q =>
    Pair.open(A, B, R, q, a2 => bu =>
      Run.set(t, addr, body, wait, R, m)(a1)(bu)(o)(f(a2))
    )
  )

# The actions of a run keep the coin
# ----------------------------------

# If q holds of the state with what is left put at `self`, q holds of the
# step that puts it, or fails for there is none.
def Exec.send_put_all(
  +e: exec.Exec,
  +self: hash.Hash,
  left: Maybe<&2, state.Entry>,
  -q: Exec.Q()
) -> (
  (
    @l: state.Entry ->
    {left == Some{l} : Maybe<&2, state.Entry>} ->
    q(state.State.set(exec.Exec.tree(e), self, l))(exec.Exec.calls(e))
  ) ->
  Exec.all(exec.Exec.send.put(e, self, left), q)
):
  match left:
    case None{}:
      f => Unit{}
    case Some{+l}:
      f => Exec.put_all(e, self, l, q)(f(l)({==}))

# What holds of x holds of the step that fails or gives x.
def Exec.pick_fail(c: Bool, -w: exec.Stop, -x: exec.Exec, -q: Exec.Q()) -> (
  Exec.at(q, x) ->
  Exec.all(Bool.pick(Exec.Out(), c, Fail{w}, Done{x}), q)
):
  match c:
    case False{}:
      a => a
    case True{}:
      a => Unit{}

# None is not Some; two Some that are one are of one thing.
def Maybe.clash(
  -A: Data,
  -x: A,
  e: {None{} == Some{x} : Maybe<&2, A>}
) -> Empty:
  %e : Bool.pick(Type, Maybe.is_some(&2, A, _), Empty, Unit)
  Unit{}

def Maybe.some_same(
  -A: Data,
  -x: A,
  -y: A,
  e: {Some{x} == Some{y} : Maybe<&2, A>}
) -> {x == y : A}:
  -M = Maybe<&2, A>
  -of = {m => Maybe.default(&2, A, m, x) : M -> A}
  Equal.cong(M, A, of, Some{x}, Some{y}, e)

# If the sender's entry less the coin is l, the entry is an account's, and
# l is that account with the coin less; c is whether it has less.
def Exec.from_pick(c: Bool, -x: state.Entry, -l: state.Entry) -> (
  {
    Bool.pick(Maybe<&2, state.Entry>, c, None{}, Some{x}) == Some{l}
    : Maybe<&2, state.Entry>
  } ->
  {x == l : state.Entry}
):
  match c:
    case False{}:
      e => Maybe.some_same(state.Entry, x, l, e)
    case True{}:
      e => Empty.absurd({x == l : state.Entry}, Maybe.clash(state.Entry, l, e))

def Exec.from_one(
  entry: Maybe<&2, state.Entry>,
  +coin: word.U64,
  -l: state.Entry,
  -R: Type
) -> (
  {exec.Exec.send.from(entry, coin) == Some{l} : Maybe<&2, state.Entry>} ->
  (
    @key: hash.Hash ->
    @have: word.U64 ->
    {entry == Some{state.User{key, have}} : Maybe<&2, state.Entry>} ->
    {state.User{key, word.U64.sub(have, coin)} == l : state.Entry} ->
    R
  ) ->
  R
):
  match entry:
    case None{}:
      e => f => Empty.absurd(R, Maybe.clash(state.Entry, l, e))
    case Some{state.User{+key, +have}}:
      -x = {state.User{key, word.U64.sub(have, coin)} : state.Entry}
      e => f => f(key)(have)({==})(
        Exec.from_pick(word.U64.is_lt(have, coin), x, l)(e)
      )
    case Some{state.Cont{c, m, s}}:
      e => f => Empty.absurd(R, Maybe.clash(state.Entry, l, e))
    case Some{state.Busy{}}:
      e => f => Empty.absurd(R, Maybe.clash(state.Entry, l, e))

# Send takes the coin: of the coin that the run keeps, that much is then
# on its way, and a main waits.
def Exec.take_all(e: exec.Exec, +coin: word.U64, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.send.take(e, coin), Run.low(k, coin))
):
  match e:
    case exec.Exec{_, _, _, _, _, Nil{}, _, _, _}:
      a => Unit{}
    case exec.Exec{
      +book,
      +root,
      +high,
      +heat,
      +code,
      exec.Call{+self, +from, +n, +c0, +stat} <> Nil{},
      +main,
      +gave,
      +sent
    }:
      -N = word.U64
      -M = Maybe<&2, state.Entry>
      -E = exec.Exec
      -O = Exec.Out()
      -p = word.U64.add
      +z = word.U64.zero()
      +d = {exec.Call{self, from, n, c0, stat} : exec.Call}
      +w = {[d] : List<&2, exec.Call>}
      +x = {exec.Exec{book, root, high, heat, code, w, main, gave, sent} : E}
      +T = laws.Tree.coin(root)
      -lo = Run.low(k, coin)
      +at = state.State.get(root, self)
      +left = exec.Exec.send.from(at, coin)
      -G = {l => lo(state.State.set(root, self, l))(w) : state.Entry -> Type}
      -P = {
        t => w2 => @l: state.Entry -> {left == Some{l} : M} -> lo(state.State.set(t, self, l))(w2)
        : Exec.Q()
      }
      -rest = {y => exec.Exec.send.put(y, self, left) : E -> O}
      a => Exec.bind_all(exec.Exec.get(x, self), rest, P, lo)(
        Exec.get_all(x, self, P)(
          +l => g => Exec.from_one(at, coin, l, G(l))(g)(
            key => have => i => j => Run.open(k, root, w, G(l), a)(c => Inl{c})(
              m => b => v => Run.set(root, self, l, w, G(l), m)(Unit{})(Unit{})(c => Inl{c})(
                mm => bb => ce => rd =>
                  +U = laws.Tree.coin(state.State.set(root, self, l))
                  -us = {state.User{key, word.U64.sub(have, coin)} : state.Entry}
                  -cl = laws.Entry.coin
                  lw = U64.lower(U, T, have, coin)((
                    %Equal.sym(state.Entry, us, l, j) : {
                      p(U, have) == p(T, cl(_)) : N
                    }
                    %i : {p(U, Got.coin(_)) == p(T, cl(l)) : N}
                    ce
                  ))
                  Inr{(
                    (
                      (mm, bb),
                      (
                        %v : {p(p(U, z), coin) == _ : N}
                        %lw : {p(p(U, z), coin) == p(_, z) : N}
                        U64.add_swap(U, z, coin)
                      )
                    ),
                    Unit{}
                  )}
              )
            )
          )
        )
      )(
        y => b => Exec.send_put_all(y, self, left, lo)(b)
      )
    case exec.Exec{
      +book,
      +root,
      +high,
      +heat,
      +code,
      exec.Call{+self, +from, +n, +have, +stat} <> +d <> +more,
      +main,
      +gave,
      +sent
    }:
      -N = word.U64
      -L = List<&2, exec.Call>
      -p = word.U64.add
      +sv = word.U64.sub(have, coin)
      -w0 = {exec.Call{self, from, n, have, stat} <> d <> more : L}
      -w1 = {exec.Call{self, from, n, sv, stat} <> d <> more : L}
      -E = exec.Exec
      -x = {exec.Exec{book, root, high, heat, code, w1, main, gave, sent} : E}
      +T = laws.Tree.coin(root)
      +W = Calls.coin(d <> more)
      -l = p(p(T, p(sv, W)), coin)
      -lo = Run.low(k, coin)
      +less = word.U64.is_lt(have, coin)
      a => Exec.pick_fail(less, exec.Why{"Send: not enough coin"}, x, lo)(
        Run.open(k, root, w0, lo(root)(w1), a)(c => Inl{c})(
          m => b => v => Inr{(
            (
              (m, b),
              (
                %v : {l == _ : N}
                %U64.sub_add(have, coin) : {l == p(T, p(_, W)) : N}
                %U64.add_swap(sv, W, coin) : {l == p(T, _) : N}
                U64.add_assoc(T, word.U64.add(sv, W), coin)
              )
            ),
            Unit{}
          )}
        )
      )

# The run after a contract is entered: its main waits last.
def Exec.into_at(y: exec.Exec, -coin: word.U64, -argm: nanobend.Val, -into: exec.Call, -q: Exec.Q()) -> (
  q(exec.Exec.tree(y))(into <> exec.Exec.calls(y)) ->
  Exec.at(q, exec.Exec.send.into(y, coin, argm, into))
):
  match y:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

# Send gives the coin: to an account, new or not, or to a contract, which
# is entered. The coin on its way is in the state again, or with the
# contract's main, which waits last from now.
def Exec.give_all(
  e: exec.Exec,
  +addr: hash.Hash,
  +coin: word.U64,
  -argm: nanobend.Val,
  to: Maybe<&2, state.Entry>,
  -k: word.U64
) -> (
  {state.State.get(exec.Exec.tree(e), addr) == to : Maybe<&2, state.Entry>} ->
  Exec.at(Run.low(k, coin), e) ->
  Exec.all(exec.Exec.send.give(e, addr, coin, argm, to), Run.good(k))
):
  match e to:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +fun, +gave, +sent} None{}:
      -N = word.U64
      -M = Maybe<&2, state.Entry>
      -E = exec.Exec
      -O = Exec.Out()
      -p = word.U64.add
      -z = word.U64.zero()
      +x = {exec.Exec{book, root, high, heat, code, wait, fun, gave, sent} : E}
      +body = {state.User{addr, coin} : state.Entry}
      +u = state.State.set(root, addr, body)
      +T = laws.Tree.coin(root)
      +U = laws.Tree.coin(u)
      +W = Calls.coin(wait)
      -q = Run.good(k)
      -G = Run.good(k)(u)(wait)
      -at = state.State.get(root, addr)
      -no = {None{} : M}
      -ret = {y => Result.pure(&2, &2, exec.Stop, E, exec.Exec.answer(y, [])) : E -> O}
      g => a => Exec.bind_all(exec.Exec.put(x, addr, body), ret, q, q)(
        Exec.put_all(x, addr, body, q)(
          Equal.twice(M, at, no, G, g)(
            g => h => Run.open_low(k, coin, root, wait, G, a)(c => Inl{c})(
              m => b => v => sm => Run.set_idle(root, addr, body, wait, G, m)((
                %Equal.sym(M, at, no, g) : {Got.busy(_) == False{} : Bool}
                {==}
              ))(b)(c => Inl{c})(
                ap => mm => bb => ce => rd => Inr{(
                  (mm, bb),
                  (
                    %v : {p(U, W) == _ : N}
                    %U64.add_swap(T, coin, W) : {p(U, W) == _ : N}
                    %ce : {p(U, W) == p(_, W) : N}
                    %Equal.sym(M, at, no, h) : {
                      p(U, W) == p(p(U, Got.coin(_)), W) : N
                    }
                    %Equal.sym(N, p(U, z), U, U64.add_zero(U)) : {
                      p(U, W) == p(_, W) : N
                    }
                    {==}
                  )
                )}
              )
            )
          )
        )
      )(
        y => b => Exec.answer_at(y, [], q)(b)
      )
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +fun, +gave, +sent} Some{
      state.User{+key, +have}
    }:
      -N = word.U64
      -M = Maybe<&2, state.Entry>
      -E = exec.Exec
      -O = Exec.Out()
      -p = word.U64.add
      +x = {exec.Exec{book, root, high, heat, code, wait, fun, gave, sent} : E}
      +body = {state.User{key, word.U64.add(have, coin)} : state.Entry}
      +u = state.State.set(root, addr, body)
      +T = laws.Tree.coin(root)
      +U = laws.Tree.coin(u)
      +W = Calls.coin(wait)
      -q = Run.good(k)
      -G = Run.good(k)(u)(wait)
      -at = state.State.get(root, addr)
      -was = {Some{state.User{key, have}} : M}
      -ret = {y => Result.pure(&2, &2, exec.Stop, E, exec.Exec.answer(y, [])) : E -> O}
      g => a => Exec.bind_all(exec.Exec.put(x, addr, body), ret, q, q)(
        Exec.put_all(x, addr, body, q)(
          Equal.twice(M, at, was, G, g)(
            g => h => Run.open_low(k, coin, root, wait, G, a)(c => Inl{c})(
              m => b => v => sm => Run.set_idle(root, addr, body, wait, G, m)((
                %Equal.sym(M, at, was, g) : {Got.busy(_) == False{} : Bool}
                {==}
              ))(b)(c => Inl{c})(
                ap => mm => bb => ce => rd =>
                  r = U64.raise(U, T, have, coin)((
                    %h : {p(U, Got.coin(_)) == p(T, p(have, coin)) : N}
                    ce
                  ))
                  Inr{(
                    (mm, bb),
                    (
                      %v : {p(U, W) == _ : N}
                      %U64.add_swap(T, coin, W) : {p(U, W) == _ : N}
                      %r : {p(U, W) == p(_, W) : N}
                      {==}
                    )
                  )}
              )
            )
          )
        )
      )(
        y => b => Exec.answer_at(y, [], q)(b)
      )
    case exec.Exec{+book, +root, +high, +heat, +code, Nil{}, +fun, +gave, +sent} Some{
      state.Cont{+have, +n, +stat}
    }:
      -E = exec.Exec
      -L = List<&2, exec.Call>
      -nil = {Nil{} : L}
      +x = {exec.Exec{book, root, high, heat, code, Nil{}, fun, gave, sent} : E}
      -self = exec.Call.self(nil)
      -hc = word.U64.add(have, coin)
      -into = {exec.Call{addr, self, n, hc, stat} : exec.Call}
      -q = Run.good(k)
      -p2 = {t => w => Run.good(k)(t)(into <> w) : Exec.Q()}
      -O = Exec.Out()
      -ret = {y => Result.pure(&2, &2, exec.Stop, E, exec.Exec.send.into(y, coin, argm, into)) : E -> O}
      -u = state.State.set(root, addr, state.Busy{})
      -G = Run.good(k)(u)(into <> nil)
      g => a => Exec.bind_all(exec.Exec.take(x, addr), ret, p2, q)(
        Exec.put_all(x, addr, state.Busy{}, p2)(
          Run.open_low(k, coin, root, nil, G, a)(c => Inl{c})(
            m => b => v => sm => Empty.absurd(G, sm)
          )
        )
      )(
        y => b => Exec.into_at(y, coin, argm, into, q)(b)
      )
    case exec.Exec{+book, +root, +high, +heat, +code, +c <> +rest, +fun, +gave, +sent} Some{
      state.Cont{+have, +n, +stat}
    }:
      -N = word.U64
      -M = Maybe<&2, state.Entry>
      -E = exec.Exec
      -O = Exec.Out()
      -L = List<&2, exec.Call>
      -p = word.U64.add
      -z = word.U64.zero()
      +body = {state.Busy{} : state.Entry}
      +wait = {c <> rest : L}
      +x = {exec.Exec{book, root, high, heat, code, wait, fun, gave, sent} : E}
      +u = state.State.set(root, addr, body)
      -self = exec.Call.self(wait)
      +hc = word.U64.add(have, coin)
      -into = {exec.Call{addr, self, n, hc, stat} : exec.Call}
      +T = laws.Tree.coin(root)
      +U = laws.Tree.coin(u)
      +W = Calls.coin(wait)
      -q = Run.good(k)
      -p2 = {t => w => Run.good(k)(t)(into <> w) : Exec.Q()}
      -ret = {y => Result.pure(&2, &2, exec.Stop, E, exec.Exec.send.into(y, coin, argm, into)) : E -> O}
      -G = Run.good(k)(u)(into <> wait)
      -at = state.State.get(root, addr)
      -was = {Some{state.Cont{have, n, stat}} : M}
      -l = p(U, p(hc, W))
      g => a => Exec.bind_all(exec.Exec.take(x, addr), ret, p2, q)(
        Exec.put_all(x, addr, body, p2)(
          Equal.twice(M, at, was, G, g)(
            g => h => Run.open_low(k, coin, root, wait, G, a)(c => Inl{c})(
              m => b => v => sm => Run.set_idle(root, addr, body, wait, G, m)((
                %Equal.sym(M, at, was, g) : {Got.busy(_) == False{} : Bool}
                {==}
              ))(b)(c => Inl{c})(
                ap => mm => bb => ce => rd =>
                  +uh = word.U64.add(U, have)
                  sw = U64.add_swap(uh, W, coin)
                  as = U64.add_assoc(U, have, coin)
                  t = Equal.trans(N, uh, p(T, z), T, (
                    %h : {p(U, Got.coin(_)) == p(T, z) : N}
                    ce
                  ), U64.add_zero(T))
                  Inr{(
                    (mm, (rd, (ap, bb))),
                    (
                      %v : {l == _ : N}
                      %t : {l == p(p(_, W), coin) : N}
                      %Equal.sym(N, p(p(uh, W), coin), p(p(uh, coin), W), sw) : {
                        l == _ : N
                      }
                      %Equal.sym(N, p(uh, coin), p(U, hc), as) : {
                        l == p(_, W) : N
                      }
                      %Equal.sym(N, p(p(U, hc), W), l, U64.add_assoc(U, hc, W)) : {
                        l == _ : N
                      }
                      {==}
                    )
                  )}
              )
            )
          )
        )
      )(
        y => b => Exec.into_at(y, coin, argm, into, q)(b)
      )
    case exec.Exec{_, _, _, _, _, _, _, _, _} Some{state.Busy{}}:
      g => a => Unit{}

# Send's give, after a read of the address.
def Exec.to_all(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, -argm: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.low(k, coin), e) ->
  Exec.all(exec.Exec.send.to(e, addr, coin, argm), Run.good(k))
):
  -E = exec.Exec
  -O = Exec.Out()
  -M = Maybe<&2, state.Entry>
  +to = state.State.get(exec.Exec.tree(e), addr)
  -p = {t => w => {state.State.get(t, addr) == to : M} & Run.low(k, coin)(t)(w) : Exec.Q()}
  -gv = {y => exec.Exec.send.give(y, addr, coin, argm, to) : E -> O}
  a => Exec.bind_all(exec.Exec.get(e, addr), gv, p, Run.good(k))(
    Exec.get_all(e, addr, p)(({==}, a))
  )(
    +y => b =>
      -A = {state.State.get(exec.Exec.tree(y), addr) == to : M}
      -B = Run.low(k, coin)(exec.Exec.tree(y))(exec.Exec.calls(y))
      Pair.open(A, B, Exec.all(gv(y), Run.good(k)), b, g => l =>
        Exec.give_all(y, addr, coin, argm, to, k)(g)(l)
      )
  )

# So Send, whole: the coin taken is given.
def Exec.send_go_all(
  +e: exec.Exec,
  +addr: hash.Hash,
  +coin: word.U64,
  -argm: nanobend.Val,
  -k: word.U64
) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.send.go(e, addr, coin, argm), Run.good(k))
):
  -E = exec.Exec
  -O = Exec.Out()
  -q = Run.good(k)
  -lo = Run.low(k, coin)
  -to = {x => exec.Exec.send.to(x, addr, coin, argm) : E -> O}
  -take = {x => exec.Exec.send.take(x, coin) : E -> O}
  -tk = {x => Result.bind(&2, &2, exec.Stop, E, E, take(x), to) : E -> O}
  +work = exec.WORK_SEND()
  a => Exec.bind_all(exec.Exec.pay(e, work), tk, q, q)(
    Exec.pay_all(e, work, q)(a)
  )(
    +x => b => Exec.bind_all(exec.Exec.send.take(x, coin), to, lo, q)(
      Exec.take_all(x, coin, k)(b)
    )(
      y => c => Exec.to_all(y, addr, coin, argm, k)(c)
    )
  )

def Exec.send_of_all(
  +e: exec.Exec,
  parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>,
  -k: word.U64
) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.send.of(e, parts), Run.good(k))
):
  match parts:
    case Fail{s}:
      a => Unit{}
    case Done{Nil{}}:
      a => Unit{}
    case Done{x <> Nil{}}:
      a => Unit{}
    case Done{x <> y <> Nil{}}:
      a => Unit{}
    case Done{+x <> +y <> +z <> Nil{}}:
      +h = vm.Val.hash(x)
      +c = nanobend.Val.numb(y)
      -g = {u => exec.Exec.send.go(e, h, c, z) : Unit -> Exec.Out()}
      a => Exec.near_val_all(exec.Val.near(x), g, Run.good(k))(Exec.send_go_all(e, h, c, z, k)(a))
    case Done{x <> y <> z <> u <> v}:
      a => Unit{}

def Exec.send_all(+e: exec.Exec, v: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.send(e, v), Run.good(k))
):
  Exec.send_of_all(e, exec.Val.parts(2n, v), k)

# Inst
# ----

# If q holds of x when ok, q holds of the step that must have ok.
def Exec.must_ok(-e: exec.Exec, ok: Bool, -why: String, -q: Exec.Q()) -> (
  ({ok == True{} : Bool} -> Exec.at(q, e)) ->
  Exec.all(exec.Exec.must(e, ok, why), q)
):
  match ok:
    case False{}:
      f => Unit{}
    case True{}:
      f => f({==})

# An address that Inst may take holds no waiting contract, and its coin
# is what Inst keeps.
def Exec.free_idle(at: Maybe<&2, state.Entry>) -> (
  {exec.Exec.inst.free(at) == True{} : Bool} ->
  {Got.busy(at) == False{} : Bool}
):
  match at:
    case None{}:
      e => {==}
    case Some{state.User{key, coin}}:
      e => {==}
    case Some{state.Cont{coin, main, stat}}:
      e => Empty.absurd({False{} == False{} : Bool}, Bool.clash(e))
    case Some{state.Busy{}}:
      e => Empty.absurd({True{} == False{} : Bool}, Bool.clash(e))

def Exec.free_coin(at: Maybe<&2, state.Entry>) -> (
  {exec.Exec.inst.free(at) == True{} : Bool} ->
  {exec.Exec.inst.coin(at) == Got.coin(at) : word.U64}
):
  match at:
    case None{}:
      e => {==}
    case Some{state.User{key, coin}}:
      e => {==}
    case Some{state.Cont{coin, main, stat}}:
      -T = {word.U64.zero() == coin : word.U64}
      e => Empty.absurd(T, Bool.clash(e))
    case Some{state.Busy{}}:
      e => {==}

# If q holds of the state with the contract put, whatever its state is,
# q holds of the end of Inst.
def Exec.inst_end_all(+x: exec.Exec, +addr: hash.Hash, +c: word.U64, +main: word.U64, -q: Exec.Q()) -> (
  (
    @gave: nanobend.Val ->
    q(state.State.set(exec.Exec.tree(x), addr, state.Cont{c, main, gave}))(exec.Exec.calls(x))
  ) ->
  Exec.all(exec.Exec.inst.end(x, addr, c, main), q)
):
  -E = exec.Exec
  -O = Exec.Out()
  +stat = {state.Cont{c, main, exec.Exec.gave(x)} : state.Entry}
  -h = exec.Hash.numbs(addr)
  -ret = {y => Result.pure(&2, &2, exec.Stop, E, exec.Exec.answer(y, h)) : E -> O}
  f => Exec.bind_all(exec.Exec.put(x, addr, stat), ret, q, q)(
    Exec.put_all(x, addr, stat, q)(f(exec.Exec.gave(x)))
  )(
    y => b => Exec.answer_at(y, h, q)(b)
  )

# Inst keeps the coin: the contract made takes the coin that was at its
# address, and no other.
def Exec.inst_go_all(
  e: exec.Exec,
  +main: word.U64,
  +init: word.U64,
  +salt: word.U64,
  +argm: nanobend.Val,
  -k: word.U64
) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.inst.go(e, main, init, salt, argm), Run.good(k))
):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +fun, +gave, +sent}:
      -E = exec.Exec
      -O = Exec.Out()
      -N = word.U64
      -T = state.Tree
      -L = List<&2, exec.Call>
      -M = Maybe<&2, state.Entry>
      -p = word.U64.add
      +x0 = {exec.Exec{book, root, high, heat, code, wait, fun, gave, sent} : E}
      +bk = exec.Exec.book(x0)
      +size = word.U64.from_u32(nanobend.Book.size(bk))
      +known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
      +d = nanobend.Book.def(bk, word.U64.lo(init))
      stat = vm.Def.main(bk, nanobend.Book.def(bk, word.U64.lo(main)))
      +fits = exec.Exec.inst.fits(bk, d, stat)
      +addr = hash.Hash.with(exec.Exec.self(x0), salt)
      +at = state.State.get(root, addr)
      +free = exec.Exec.inst.free(at)
      +c = exec.Exec.inst.coin(at)
      +fun = nanobend.Def.fun(d)
      +w1 = {"Inst: the Book has no such entry" : String}
      +w2 = {"Inst: not a main and the init of its state" : String}
      +w3 = {"Inst: the address is taken" : String}
      -q = Run.good(k)
      -F = {free == True{} : Bool}
      -G2 = {t => w => @gv: nanobend.Val -> q(state.State.set(t, addr, state.Cont{c, main, gv}))(w) : Exec.Q()}
      -B = {m => f => Result.bind(&2, &2, exec.Stop, E, E, m, f) : O -> (E -> O) -> O}
      -f5 = {x => exec.Exec.inst.end(x, addr, c, main) : E -> O}
      +then = {exec.ThenInst{addr, c, main} : exec.Then}
      -f4 = {x => exec.Exec.after(exec.Exec.run(x, fun, argm, then), then) : E -> O}
      -f3 = {x => B(exec.Exec.must(x, free, w3), f4) : E -> O}
      -f2 = {x => B(exec.Exec.must(x, fits, w2), f3) : E -> O}
      -f1 = {x => B(exec.Exec.must(x, known, w1), f2) : E -> O}
      -f0 = {x => B(exec.Exec.get(x, addr), f1) : E -> O}
      +cost = exec.WORK_INST()
      -q1 = {t => w => {t == root : T} & {w == wait : L} : Exec.Q()}
      a => Exec.bind_all(exec.Exec.pay(x0, cost), f0, q1, q)(
        Exec.pay_all(x0, cost, q1)(({==}, {==}))
      )(
        +x1 => b1 => Exec.bind_all(exec.Exec.get(x1, addr), f1, q1, q)(
          Exec.get_all(x1, addr, q1)(b1)
        )(
          +x2 => b2 => Exec.bind_all(exec.Exec.must(x2, known, w1), f2, q1, q)(
            Exec.must_all(x2, known, w1, q1)(b2)
          )(
            +x3 => b3 => Exec.bind_all(exec.Exec.must(x3, fits, w2), f3, q1, q)(
              Exec.must_all(x3, fits, w2, q1)(b3)
            )(
              +x4 => b4 => Exec.bind_all(exec.Exec.must(x4, free, w3), f4, G2, q)(
                Exec.must_ok(x4, free, w3, G2)(ok =>
                  -tr = exec.Exec.tree(x4)
                  -cs = exec.Exec.calls(x4)
                  -E1 = {tr == root : T}
                  -E2 = {cs == wait : L}
                  Pair.open(E1, E2, G2(tr)(cs), b4, e1 => e2 =>
                    %Equal.sym(T, tr, root, e1) : G2(_)(cs)
                    %Equal.sym(L, cs, wait, e2) : G2(root)(_)
                    gv =>
                      +body = {state.Cont{c, main, gv} : state.Entry}
                      -G = q(state.State.set(root, addr, body))(wait)
                      +U = laws.Tree.coin(state.State.set(root, addr, body))
                      +Tc = laws.Tree.coin(root)
                      -W = Calls.coin(wait)
                      +g = Got.coin(at)
                      Equal.twice(Bool, free, True{}, G, ok)(
                        o1 => o2 => Run.open(k, root, wait, G, a)(cl => Inl{cl})(
                          m => b => v =>
                            Run.set_idle(root, addr, body, wait, G, m)(
                              Exec.free_idle(at)(o1)
                            )(b)(cl => Inl{cl})(
                              ap => mm => bb => ce => rd =>
                                can = U64.add_cancel(U, Tc, g)((
                                  %Exec.free_coin(at)(o2) : {
                                    p(U, g) == p(Tc, _) : N
                                  }
                                  ce
                                ))
                                Inr{(
                                  (mm, bb),
                                  (
                                    %v : {p(U, W) == _ : N}
                                    %can : {p(U, W) == p(_, W) : N}
                                    {==}
                                  )
                                )}
                            )
                        )
                      )
                  )
                )
              )(
                +x5 => b5 =>
                  +r = exec.Exec.run(x5, fun, argm, then)
                  Exec.bind_all(exec.Exec.why("Inst: ", r), f5, G2, q)(
                    Exec.why_all("Inst: ", r, G2)(Exec.run_all(x5, fun, argm, then, G2)(b5))
                  )(
                    +x6 => b6 => Exec.inst_end_all(x6, addr, c, main, q)(b6)
                  )
              )
            )
          )
        )
      )

def Exec.inst_of_all(
  +e: exec.Exec,
  parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>,
  -k: word.U64
) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.inst.of(e, parts), Run.good(k))
):
  match parts:
    case Fail{s}:
      a => Unit{}
    case Done{Nil{}}:
      a => Unit{}
    case Done{m <> Nil{}}:
      a => Unit{}
    case Done{m <> i <> Nil{}}:
      a => Unit{}
    case Done{m <> i <> t <> Nil{}}:
      a => Unit{}
    case Done{m <> i <> t <> g <> Nil{}}:
      +main = nanobend.Val.numb(m)
      +init = nanobend.Val.numb(i)
      Exec.inst_go_all(e, main, init, nanobend.Val.numb(t), g, k)
    case Done{m <> i <> t <> g <> x <> y}:
      a => Unit{}

def Exec.inst_all(+e: exec.Exec, v: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.inst(e, v), Run.good(k))
):
  Exec.inst_of_all(e, exec.Val.parts(3n, v), k)

# Done, and the rest of a step
# ----------------------------

# The state that a main left with its Exec changes no coin.
def Exec.keep_at(e: exec.Exec, -stat: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.at(Run.good(k), exec.Exec.keep(e, stat))
):
  match e:
    case exec.Exec{_, _, _, _, _, Nil{}, _, _, _}:
      a => a
    case exec.Exec{_, _, _, _, _, exec.Call{s, f, n, co, st} <> Nil{}, _, _, _}:
      a => a
    case exec.Exec{_, _, _, _, _, exec.Call{s, f, n, co, st} <> d <> more, _, _, _}:
      a => a

# The run with other calls waiting.
def Exec.wait_at(y: exec.Exec, -w: List<&2, exec.Call>, -q: Exec.Q()) -> (
  q(exec.Exec.tree(y))(w) -> Exec.at(q, exec.Exec.wait(y, w))
):
  match y:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      a => a

# Done keeps the coin: a contract's main that ends puts its coin back in its
# entry, which was Busy.
def Exec.done_all(e: exec.Exec, stat: nanobend.Val, retr: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.done(e, stat, retr), Run.good(k))
):
  match e:
    case exec.Exec{_, _, _, _, _, Nil{}, _, _, _}:
      a => a
    case exec.Exec{_, _, _, _, _, exec.Call{s, f, n, co, st} <> Nil{}, _, _, _}:
      a => a
    case exec.Exec{
      +book,
      +root,
      +high,
      +heat,
      +code,
      exec.Call{+self, +from, +n, +coin, +cs} <> +c <> +rest,
      +fun,
      +gave,
      +sent
    }:
      -N = word.U64
      -M = Maybe<&2, state.Entry>
      -E = exec.Exec
      -O = Exec.Out()
      -L = List<&2, exec.Call>
      -p = word.U64.add
      -z = word.U64.zero()
      +w1 = {c <> rest : L}
      +w0 = {exec.Call{self, from, n, coin, cs} <> w1 : L}
      +x = {exec.Exec{book, root, high, heat, code, w0, fun, gave, sent} : E}
      +body = {state.Cont{coin, n, stat} : state.Entry}
      -q = Run.good(k)
      -p2 = {t => w => Run.good(k)(t)(w1) : Exec.Q()}
      -f = {y => exec.Exec.call(exec.Exec.give(exec.Exec.wait(y, w1), retr), exec.ThenCall{}) : E -> O}
      +u = state.State.set(root, self, body)
      +T = laws.Tree.coin(root)
      +U = laws.Tree.coin(u)
      +W = Calls.coin(w1)
      -G = Run.good(k)(u)(w1)
      -busy = {Some{state.Busy{}} : M}
      -H = {state.State.get(root, self) == busy : M}
      -A = Calls.apart(self, w1)
      -Bs = Calls.busy(root, w1)
      a => Exec.bind_all(exec.Exec.put(x, self, body), f, p2, q)(
        Exec.put_all(x, self, body, p2)(
          Run.open(k, root, w0, G, a)(cl => Inl{cl})(
            m => b => v => Pair.open(H, A & Bs, G, b, h => r =>
              Pair.open(A, Bs, G, r, ap => bu =>
                Run.set(root, self, body, w1, G, m)(ap)(bu)(cl => Inl{cl})(
                  mm => bb => ce => rd =>
                    -gs = state.State.get(root, self)
                    -fc = {mm2 => p(U, Got.coin(mm2)) : M -> N}
                    ce2 = Equal.trans(N, p(U, z), p(U, Got.coin(gs)), p(T, coin),
                      Equal.cong(M, N, fc, busy, gs, Equal.sym(M, gs, busy, h)), ce)
                    eu = Equal.trans(N, p(T, coin), p(U, z), U,
                      Equal.sym(N, p(U, z), p(T, coin), ce2), U64.add_zero(U))
                    Inr{(
                      (mm, bb),
                      (
                        %v : {p(U, W) == _ : N}
                        %eu : {p(_, W) == p(T, p(coin, W)) : N}
                        U64.add_assoc(T, coin, W)
                      )
                    )}
                )
              )
            )
          )
        )
      )(
        +y => b =>
          +yw = exec.Exec.wait(y, w1)
          Exec.call_all(exec.Exec.give(yw, retr), exec.ThenCall{}, q, Unit{})(
            Exec.give_at(yw, retr, q)(Exec.wait_at(y, w1, q)(b))
          )
      )

# An action keeps the coin.
def Exec.actn_all(actn: nanobend.Val, +e: exec.Exec, way: Nat, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.actn(actn, e, way), Run.good(k))
):
  match actn way:
    case nanobend.VInj{_, False{}, v} 0n:
      Exec.defn_all(e, v, Run.good(k))
    case nanobend.VInj{_, False{}, v} 1n:
      Exec.inst_all(e, v, k)
    case nanobend.VInj{_, False{}, v} 2n:
      Exec.send_all(e, v, k)
    case nanobend.VInj{_, True{}, v} 2n:
      Exec.hash_all(e, v, Run.good(k))
    case nanobend.VInj{_, False{}, v} 3n+w:
      a => Unit{}
    case nanobend.VInj{_, True{}, v} 0n:
      Exec.actn_all(v, e, 1n, k)
    case nanobend.VInj{_, True{}, v} 1n:
      Exec.actn_all(v, e, 2n, k)
    case nanobend.VInj{_, True{}, v} 3n+w:
      Exec.actn_all(v, e, 4n+w, k)
    case nanobend.VOne{} way:
      a => Unit{}
    case nanobend.VNum{x} way:
      a => Unit{}
    case nanobend.VTup{c, x, y} way:
      a => Unit{}
    case nanobend.VRow{n, b, x} way:
      a => Unit{}
    case nanobend.VFar{at, t} way:
      a => Unit{}

# So does a step.
def Exec.step_exec_all(+e: exec.Exec, +actn: nanobend.Val, stat: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.step.exec(e, actn, stat), Run.good(k))
):
  -E = exec.Exec
  -O = Exec.Out()
  -q = Run.good(k)
  -call = {x => exec.Exec.call(x, exec.ThenCall{}) : E -> O}
  +ek = exec.Exec.keep(e, stat)
  a => Exec.bind_all(exec.Exec.actn(actn, ek, 0n), call, q, q)(
    Exec.actn_all(actn, ek, 0n, k)(Exec.keep_at(e, stat, k)(a))
  )(
    x => b => Exec.call_all(x, exec.ThenCall{}, q, Unit{})(b)
  )

def Exec.step_go_all(+e: exec.Exec, io: nanobend.Val, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.step.go(e, io), Run.good(k))
):
  match io:
    case nanobend.VInj{_, True{}, nanobend.VTup{_, actn, stat}}:
      Exec.step_exec_all(e, actn, stat, k)
    case nanobend.VInj{_, False{}, nanobend.VTup{_, stat, retr}}:
      Exec.done_all(e, stat, retr, k)
    case nanobend.VInj{_, b, nanobend.VOne{}}:
      a => Unit{}
    case nanobend.VInj{_, b, nanobend.VNum{x}}:
      a => Unit{}
    case nanobend.VInj{_, b, nanobend.VInj{c, y, z}}:
      a => Unit{}
    case nanobend.VInj{_, b, nanobend.VRow{n, y, z}}:
      a => Unit{}
    case nanobend.VInj{_, b, nanobend.VFar{at, t}}:
      a => Unit{}
    case nanobend.VFar{at, t}:
      a => Unit{}
    case nanobend.VOne{}:
      a => Unit{}
    case nanobend.VNum{x}:
      a => Unit{}
    case nanobend.VTup{c, x, y}:
      a => Unit{}
    case nanobend.VRow{n, y, z}:
      a => Unit{}

def Exec.step_all(+e: exec.Exec, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.step(e), Run.good(k))
):
  Exec.step_go_all(e, exec.Exec.gave(e), k)

# At the loop's end no main waits: the state holds the coin.
def Run.fin(k: word.U64) -> Exec.Q():
  t => w => Or(laws.Keys.clash, {laws.Tree.coin(t) == k : word.U64})

def Run.fin_of(+t: state.Tree, -k: word.U64, a: Run.good(k)(t)(Nil{})) -> Run.fin(k)(t)(Nil{}):
  match a:
    case Inl{c}:
      Inl{c}
    case Inr{g}:
      (mb, v) = g
      -N = word.U64
      +ct = laws.Tree.coin(t)
      Inr{Equal.trans(N, ct, word.U64.add(ct, word.U64.zero()), k, Equal.sym(N, word.U64.add(ct, word.U64.zero()), ct, U64.add_zero(ct)), v)}

def Exec.loop_next_all(
  r: Exec.Out(),
  -rest: exec.Exec -> Exec.Out(),
  -left: Nat,
  -k: word.U64
) -> (
  Exec.all(r, Run.good(k)) ->
  (@x: exec.Exec -> Exec.at(Run.good(k), x) -> Exec.all(rest(x), Run.fin(k))) ->
  Exec.all(exec.Exec.loop.next(r, rest, left), Run.fin(k))
):
  match r:
    case Fail{exec.Why{w}}:
      a => f => Unit{}
    case Fail{exec.Want{at, key}}:
      a => f => Unit{}
    case Fail{exec.Lack{at, t}}:
      a => f => Unit{}
    case Fail{exec.Stall{at, t, ran, x, then}}:
      a => f => Unit{}
    case Fail{exec.Hold{at, w, n}}:
      a => f => Unit{}
    case Fail{exec.Wants{at, n}}:
      a => f => Unit{}
    case Done{exec.Exec{b, +rt, h, he, c, Nil{}, m, g, s}}:
      a => f => Run.fin_of(rt, k, a)
    case Done{exec.Exec{b, rt, h, he, c, w0 <> ws, m, g, s}}:
      a => f => f(exec.Exec{b, rt, h, he, c, w0 <> ws, m, g, s})(a)

def Exec.loop_go_all(
  r: Exec.Out(),
  -rest: exec.Exec -> Exec.Out(),
  -from: exec.Exec,
  -left: Nat,
  -k: word.U64
) -> (
  Exec.all(r, Run.good(k)) ->
  (@x: exec.Exec -> Exec.at(Run.good(k), x) -> Exec.all(rest(x), Run.fin(k))) ->
  Exec.all(exec.Exec.loop.go(r, rest, from, left), Run.fin(k))
):
  match r:
    case Fail{exec.Why{w}}:
      a => f => Unit{}
    case Fail{exec.Want{at, key}}:
      a => f => Unit{}
    case Fail{exec.Lack{at, t}}:
      a => f => Unit{}
    case Fail{exec.Stall{at, t, ran, x, then}}:
      a => f => Unit{}
    case Fail{exec.Hold{at, w, n}}:
      a => f => Unit{}
    case Fail{exec.Wants{at, n}}:
      a => f => Unit{}
    case Done{x}:
      a => f => Exec.loop_next_all(Done{x}, rest, left, k)(a)(f)

def Exec.loop_all(turns: Nat, +e: exec.Exec, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Exec.loop(turns, e), Run.fin(k))
):
  match turns:
    case 0n:
      a => Unit{}
    case 1n+t:
      a => Exec.loop_go_all(exec.Exec.step(e), x => exec.Exec.loop(t, x), e, t, k)(
        Exec.step_all(e, k)(a)
      )(
        x => b => Exec.loop_all(t, x, k)(b)
      )

def Exec.first_all(
  r: Exec.Out(),
  -rest: exec.Exec -> Exec.Out(),
  -turns: Nat,
  -k: word.U64
) -> (
  Exec.all(r, Run.good(k)) ->
  (@x: exec.Exec -> Exec.at(Run.good(k), x) -> Exec.all(rest(x), Run.fin(k))) ->
  Exec.all(exec.Exec.first(r, rest, turns), Run.fin(k))
):
  match r:
    case Fail{exec.Why{w}}:
      a => f => Unit{}
    case Fail{exec.Want{at, key}}:
      a => f => Unit{}
    case Fail{exec.Lack{at, t}}:
      a => f => Unit{}
    case Fail{exec.Stall{at, t, ran, x, then}}:
      a => f => Unit{}
    case Fail{exec.Hold{at, w, n}}:
      a => f => Unit{}
    case Fail{exec.Wants{at, n}}:
      a => f => Unit{}
    case Done{x}:
      a => f => f(x)(a)

# A body's run keeps the coin: what it ends with holds what it began with.
def Exec.tx_run_all(+e: exec.Exec, +owed: Nat, turns: Nat, -k: word.U64) -> (
  Exec.at(Run.good(k), e) ->
  Exec.all(exec.Tx.apply.run(e, owed, turns), Run.fin(k))
):
  -E = exec.Exec
  -O = Exec.Out()
  -q = Run.good(k)
  -lp = {x => exec.Exec.loop(turns, x) : E -> O}
  -cl = {x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), lp, turns) : E -> O}
  a => Exec.bind_all(exec.Exec.pay(e, owed), cl, q, Run.fin(k))(
    Exec.pay_all(e, owed, q)(a)
  )(
    +x => b => Exec.first_all(exec.Exec.call(x, exec.ThenFirst{}), lp, turns, k)(
      Exec.call_all(x, exec.ThenFirst{}, q, Unit{})(b)
    )(
      y => c => Exec.loop_all(turns, y, k)(c)
    )
  )

# A Tx keeps the coin
# -------------------

def Grown.tree(g: state.Grown) -> state.Tree:
  match g:
    case state.Grown{tree, end}:
      tree

def Filled.entry(f: state.Filled) -> state.Entry:
  match f:
    case state.Filled{entry, end}:
      entry

# A kept entry has the coin it had.
def Cont.kept_coin(+coin: word.U64, -main: word.U64, w: nanobend.Wrote) -> {
  laws.Entry.coin(Filled.entry(state.Entry.cont(coin, main, w))) == coin : word.U64
}:
  match w:
    case nanobend.Wrote{stat, end}:
      {==}

def Entry.kept_coin(e: state.Entry, end: Nat) -> {
  laws.Entry.coin(Filled.entry(state.Entry.kept(e, end))) == laws.Entry.coin(e) : word.U64
}:
  match e:
    case state.User{key, coin}:
      {==}
    case state.Cont{+coin, main, stat}:
      Cont.kept_coin(coin, main, nanobend.Val.kept(stat, 2n+end))
    case state.Busy{}:
      {==}

def Leaf.kept_coin(-at: Nat, -addr: hash.Hash, f: state.Filled) -> {
  laws.Tree.coin(Grown.tree(state.Tree.leaf.kept(at, addr, f))) == laws.Entry.coin(Filled.entry(f))
  : word.U64
}:
  match f:
    case state.Filled{body, end}:
      {==}

def Node.end_coin(
  -at: Nat, -bit: Nat, +z: state.Tree, g: state.Grown, -co: word.U64,
  ho: {laws.Tree.coin(Grown.tree(g)) == co : word.U64}
) -> {
  laws.Tree.coin(Grown.tree(state.Tree.node.end(at, bit, z, g)))
  == word.U64.add(laws.Tree.coin(z), co)
  : word.U64
}:
  match g:
    case state.Grown{one, end}:
      -N = word.U64
      %ho : {word.U64.add(laws.Tree.coin(z), laws.Tree.coin(one)) == word.U64.add(laws.Tree.coin(z), _) : N}
      {==}

def Node.kept_coin(
  -at: Nat,
  -bit: Nat,
  g: state.Grown,
  rest: Nat -> state.Grown,
  -co: word.U64,
  ho: @e: Nat -> {laws.Tree.coin(Grown.tree(rest(e))) == co : word.U64}
) -> {
  laws.Tree.coin(Grown.tree(state.Tree.node.kept(at, bit, g, rest)))
  == word.U64.add(laws.Tree.coin(Grown.tree(g)), co)
  : word.U64
}:
  match g:
    case state.Grown{+zero, +end}:
      Node.end_coin(at, bit, zero, rest(end), co, ho(end))

# A tree kept has the coin it had.
def Tree.kept_coin(t: state.Tree, +end: Nat) -> {
  laws.Tree.coin(Grown.tree(state.Tree.kept(t, end))) == laws.Tree.coin(t) : word.U64
}:
  match t:
    case state.Void{}:
      {==}
    case state.Far{at}:
      {==}
    case state.Leaf{state.Old{at}, addr, body}:
      {==}
    case state.Leaf{state.New{}, +addr, +body}:
      -N = word.U64
      +at = end
      %Entry.kept_coin(body, 4n+at) : {
        laws.Tree.coin(Grown.tree(state.Tree.leaf.kept(at, addr, state.Entry.kept(body, 4n+at))))
        == _ : N
      }
      Leaf.kept_coin(at, addr, state.Entry.kept(body, 4n+at))
    case state.Node{state.Old{at}, bit, zero, one}:
      {==}
    case state.Node{state.New{}, +bit, +zero, +one}:
      -N = word.U64
      +at = end
      +g = state.Tree.kept(zero, 1n+at)
      rest = {e => state.Tree.kept(one, e) : Nat -> state.Grown}
      +co = laws.Tree.coin(one)
      %Tree.kept_coin(zero, 1n+at) : {
        laws.Tree.coin(Grown.tree(state.Tree.node.kept(at, bit, g, rest)))
        == word.U64.add(_, co) : N
      }
      Node.kept_coin(at, bit, g, rest, co, e => Tree.kept_coin(one, e))

# The coin of a Land's state is k, or two addresses share a key.
def Land.root(l: exec.Land) -> state.Tree:
  match l:
    case exec.Land{book, root, why, left}:
      root

def Coin.is(k: word.U64, l: exec.Land) -> Type:
  Or(laws.Keys.clash, {laws.Tree.coin(Land.root(l)) == k : word.U64})

def Coins.kept(-book: vm.Vm, -w: String, g: state.Grown, -k: word.U64,
  h: {laws.Tree.coin(Grown.tree(g)) == k : word.U64}
) -> Coin.is(k, exec.Tx.apply.kept(book, w, g)):
  match g:
    case state.Grown{tree, end}:
      Inr{h}

# A Tx whose body failed leaves the state after its fee, kept.
def Coins.fail(+book: vm.Vm, +root: state.Tree, +from: hash.Hash, +user: state.Entry, w: String) ->
  Coin.is(laws.Tree.coin(state.State.set(root, from, user)), exec.Tx.apply.fail(book, root, from, user, w)):
  +paid = state.State.set(root, from, user)
  +g = state.Tree.kept(paid, vm.Vm.fill(book))
  Coins.kept(book, w, g, laws.Tree.coin(paid), Tree.kept_coin(paid, vm.Vm.fill(book)))

def Coins.sized(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +next: vm.Vm,
  +room: Nat,
  +code: Nat,
  +work: Nat,
  g: state.Grown,
  hg: Or(laws.Keys.clash, {laws.Tree.coin(Grown.tree(g)) == laws.Tree.coin(state.State.set(root, from, user)) : word.U64})
) -> Coin.is(
  laws.Tree.coin(state.State.set(root, from, user)),
  exec.Tx.apply.sized(book, root, from, user, next, room, code, work, g)
):
  match g:
    case state.Grown{tree, +end}:
      -k = laws.Tree.coin(state.State.set(root, from, user))
      +wrote = Nat.sub(end, vm.Vm.fill(book))
      fits = Nat.is_le(code, room) && Nat.is_le(wrote, Nat.sub(room, code))
      -l = {exec.Land{vm.Vm.fill.put(next, end), tree, "", work} : exec.Land}
      -kept = {u => l : Unit -> exec.Land}
      -out = {u => exec.Tx.apply.fail(book, root, from, user, "out of size") : Unit -> exec.Land}
      -P = {x => Coin.is(k, x) : exec.Land -> Type}
      Bool.if_both(exec.Land, fits, kept, out, P, hg, Coins.fail(book, root, from, user, "out of size"))

def Coins.end(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +room: Nat,
  r: Exec.Out(),
  hr: Exec.all(r, Run.fin(laws.Tree.coin(state.State.set(root, from, user))))
) -> All.land(
  exec.Tx.apply.end(book, root, from, user, room, r),
  x => Coin.is(laws.Tree.coin(state.State.set(root, from, user)), x)
):
  match r:
    case Fail{exec.Why{why}}:
      Coins.fail(book, root, from, user, why)
    case Fail{exec.Want{at, key}}:
      Coins.fail(book, root, from, user, "a read met the file outside a step")
    case Fail{exec.Lack{at, lt}}:
      Coins.fail(book, root, from, user, "a read met the file outside a step")
    case Fail{exec.Stall{at, st, sr, se, sn}}:
      Coins.fail(book, root, from, user, "a read met the file outside a step")
    case Fail{exec.Hold{at, hw, ht}}:
      Unit{}
    case Fail{exec.Wants{at, k}}:
      Unit{}
    case Done{exec.Exec{+next, +tree, high, heat, code, wait, fun, gave, sent}}:
      -N = word.U64
      -C = laws.Keys.clash
      -k = laws.Tree.coin(state.State.set(root, from, user))
      +g = state.Tree.kept(tree, vm.Vm.fill(next))
      work = nanobend.Heat.left(heat)
      -T1 = {laws.Tree.coin(tree) == k : N}
      -T2 = {laws.Tree.coin(Grown.tree(g)) == k : N}
      kc = Tree.kept_coin(tree, vm.Vm.fill(next))
      hg = Or.use(C, T1, Or(C, T2), hr, c => Inl{c}, e =>
        Inr{Equal.trans(N, laws.Tree.coin(Grown.tree(g)), laws.Tree.coin(tree), k, kc, e)}
      )
      Coins.sized(book, root, from, user, next, room, code, work, g, hg)

def Coins.reached(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +owed: Nat,
  +born: Nat,
  +seen: nanobend.Seen,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  +r: Tree.root(K(root)),
  body: nanobend.Body
) -> (
  -paid: state.Tree = state.State.set(root, from, user)
  -p: exec.Paid = exec.Paid{root, from, user, paid, owed, born, seen}
  All.land(exec.Tx.apply.reached(book, p, high, work, room, body), x => Coin.is(laws.Tree.coin(paid), x))
):
  match body:
    case nanobend.Body{b, None{}}:
      Coins.fail(book, root, from, user, "body: its last definition is not a main")
    case nanobend.Body{+b, Some{+last}}:
      -N = word.U64
      +paid = state.State.set(root, from, user)
      +k = laws.Tree.coin(paid)
      next = vm.Vm.body(book, b)
      left = work
      main = exec.Tx.apply.main(b, vm.Def.main(b, last))
      +zero = word.U64.zero()
      stat = nanobend.Val.sign(nanobend.VOne{}, False{})
      wait = {[exec.Call{from, from, zero, zero, stat}] : List<&2, exec.Call>}
      +turns = Nat.add(2n, Nat.div(work, exec.WORK_CALL()))
      fun = nanobend.Def.fun(last)
      none = vm.Data.val([], 0n)
      heat = nanobend.Heat.hand(nanobend.Heat.new(left, seen), born)
      +e = {exec.Exec{next, paid, high, heat, 0n, wait, fun, none, zero} : exec.Exec}
      +rr = exec.Tx.apply.run(e, owed, turns)
      -R = Result<&2, &2, exec.Stop, exec.Land>
      -a = {u => exec.Tx.apply.end(book, root, from, user, room, rr) : Unit -> R}
      -no = {u => Done{exec.Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")} : Unit -> R}
      good = {Inr{((S.sound(root, from, user, r), Unit{}), U64.add_zero(k))} : Run.good(k)(paid)(wait)}
      Bool.if_both(
        R,
        main,
        a,
        no,
        x => All.land(x, y => Coin.is(k, y)),
        Coins.end(book, root, from, user, room, rr, Exec.tx_run_all(e, owed, turns, k)(good)),
        Coins.fail(book, root, from, user, "body: its last definition is not a main")
      )

def Coins.body(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +owed: Nat,
  +born: Nat,
  +seen: nanobend.Seen,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  +r: Tree.root(K(root)),
  load: Result<&2, &2, String, nanobend.Body>
) -> (
  -paid: state.Tree = state.State.set(root, from, user)
  -p: exec.Paid = exec.Paid{root, from, user, paid, owed, born, seen}
  All.land(exec.Tx.apply.body(book, p, high, work, room, load), x => Coin.is(laws.Tree.coin(paid), x))
):
  match load:
    case Fail{why}:
      Coins.fail(book, root, from, user, "body: " ++ why)
    case Done{nanobend.Body{+b, +last}}:
      Coins.reached(book, root, from, user, owed, born, seen, high, work, room, r, nanobend.Body{b, last})

def Coins.put(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +user: state.Entry,
  +nodes: Nat,
  +born: Nat,
  toll: nanobend.Toll,
  +high: word.U64,
  +work: Nat,
  +room: Nat,
  +r: Tree.root(K(root)),
  +load: Result<&2, &2, String, nanobend.Body>
) -> (
  -paid: state.Tree = state.State.set(root, from, user)
  -p: exec.Paid = exec.Tx.apply.put(root, from, user, paid, nodes, born, toll)
  All.land(exec.Tx.apply.body(book, p, high, work, room, load), x => Coin.is(laws.Tree.coin(paid), x))
):
  match toll:
    case nanobend.Toll{w, seen}:
      Coins.body(book, root, from, user, Nat.add(w, nodes), born, seen, high, work, room, r, load)

def Coins.paid(
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  -asked: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +link: word.Vec(hash.Hash, 32n),
  +name: hash.Hash,
  +high: word.U64,
  +coin: word.U64,
  +work: Nat,
  +room: Nat,
  +seen: nanobend.Seen,
  +r: Tree.root(K(root))
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, asked, size, salt, body, sign.Sign{link}, name}
  -user: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  All.land(exec.Tx.apply.paid(book, root, t, high, coin, work, room, seen), x => Coin.is(laws.Tree.coin(state.State.set(root, from, user)), x))
):
  +user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
  nodes = exec.Walk.work(state.State.set.met(root, from), state.State.set.hashed(root, from))
  born = state.State.set.cells(root, from, user)
  toll = nanobend.Seen.reads(state.State.set.reads(root, from), seen, 0n)
  load = nanobend.Book.body(vm.Vm.book(book), exec.Bytes.text(body))
  Coins.put(book, root, from, user, nodes, born, toll, high, work, room, r, load)

# A Tx.apply.go of the user `key` that is Done{land}: land keeps the coin of
# the state after the fee.
def Coins.go(
  +net: tx.Net,
  +book: vm.Vm,
  +root: state.Tree,
  +from: hash.Hash,
  +next: hash.Hash,
  +fees: word.U64,
  +work: word.U64,
  +size: word.U64,
  +salt: word.U64,
  +body: bytes.Bytes,
  +link: word.Vec(hash.Hash, 32n),
  +name: hash.Hash,
  +high: word.U64,
  +key: hash.Hash,
  +coin: word.U64,
  +nodes: Nat,
  toll: nanobend.Toll,
  +land: exec.Land,
  +r: Tree.root(K(root))
) -> (
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name}
  -R: Type = Result<&2, &2, exec.Stop, exec.Land>
  -who: Maybe<&2, state.Entry> = Some{state.User{key, coin}}
  -go: R = exec.Tx.apply.go(net, book, root, t, high, who, nodes, toll)
  -user: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  {go == Done{land} : R} -> Coin.is(laws.Tree.coin(state.State.set(root, from, user)), land)
):
  match toll:
    case nanobend.Toll{owed, +seen}:
      -R = Result<&2, &2, exec.Stop, exec.Land>
      -L = exec.Land
      +t = {tx.Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name} : tx.Tx}
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = exec.Tx.room(size, bytes)
      +w = word.U64.size(work)
      +o = Nat.add(owed, exec.Walk.work(nodes, 1n))
      +least = Nat.is_lt(w, exec.LEAST_WORK()) || Nat.is_lt(room, exec.LEAST_ROOM())
      +unpaid = Nat.is_lt(w, o)
      +left = Nat.sub(w, o)
      +c = tx.Tx.signed(net, t, key)
      +x = exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen)
      -done = {u => x : Unit -> R}
      -w3 = {exec.Why{"the signature is not of the account's key"} : exec.Stop}
      -sig = {u => word.Bool.if(R, c, done, u => Fail{w3}) : Unit -> R}
      -w2 = {exec.Why{"the work or the size is under a Tx's least"} : exec.Stop}
      -fit = {u => word.Bool.if(R, least, u => Fail{w2}, sig) : Unit -> R}
      -w1 = {exec.Why{Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")} : exec.Stop}
      +first = unpaid || word.U64.is_lt(coin, fees)
      -user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
      -k = laws.Tree.coin(state.State.set(root, from, user))
      e =>
        d = If.done_take(c, done, w3, land)(
          If.fail_left(least, w2, sig, land)(If.fail_left(first, w1, fit, land)(e))
        )
        Equal.move(R, rr => All.land(rr, l => Coin.is(k, l)), x, Done{land}, d,
          Coins.paid(book, root, from, next, fees, work, size, salt, body, link, name, high, coin, left, room, seen, r)
        )

# The law: a Tx that lands leaves the coin of the state before, less its
# fee, unless two addresses share a key.
def laws.tx_coin(
  net,
  book,
  sets,
  from,
  next,
  fees,
  work,
  size,
  salt,
  body,
  link,
  name,
  high,
  key,
  coin,
  left,
  after,
  why,
  rest
):
  -N = word.U64
  -C = laws.Keys.clash
  -M = Maybe<&2, state.Entry>
  -R = Result<&2, &2, exec.Stop, exec.Land>
  -p = word.U64.add
  +root = laws.Tree.made(sets)
  +r = K.made(sets)
  +s = {sign.Sign{link} : sign.Sign}
  +t = {tx.Tx{from, next, fees, work, size, salt, body, s, name} : tx.Tx}
  +land = {exec.Land{left, after, why, rest} : exec.Land}
  +user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
  +paid = state.State.set(root, from, user)
  +cp = laws.Tree.coin(paid)
  +cr = laws.Tree.coin(root)
  +ca = laws.Tree.coin(after)
  nodes = state.State.get.met(root, from)
  reads = state.State.get.reads(root, from)
  toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
  -A = {ca == cp : N}
  -B = {p(cp, Got.coin(state.State.get(root, from))) == p(cr, laws.Entry.coin(user)) : N}
  -G = {p(ca, fees) == cr : N}
  -gr = state.State.get(root, from)
  -us = {Some{state.User{key, coin}} : M}
  payer => lands => Equal.twice(M, gr, us, Or(C, G), payer)(p1 => p2 =>
    cg = Coins.go(
      net, book, root, from, next, fees, work, size, salt, body, link, name, high, key, coin, nodes, toll, land, r
    )((
      %p1 : {exec.Tx.apply.go(net, book, root, t, high, _, nodes, toll) == Done{land} : R}
      At.go(net, book, root, t, high, from, state.Hash.key(from), state.Tree.wants(root, state.Hash.key(from)), land)(lands)
    ))
    sc = S.coin(root, from, user, r)
    Or.use(C, A & B, Or(C, G), Or.pair(C, A, B, cg, sc), c => Inl{c}, ab =>
      Pair.open(A, B, Or(C, G), ab, a => b =>
        lw = U64.lower(cp, cr, coin, fees)((
          %p2 : {p(cp, Got.coin(_)) == p(cr, word.U64.sub(coin, fees)) : N}
          b
        ))
        Inr{(
          %Equal.flip(N, ca, cp, a) : {p(_, fees) == cr : N}
          lw
        )}
      )
    )
  )

# The engine on a far value: engine_far
# -------------------------------------
#
# A run over a value with a far cell `at` and the run over it with that cell
# read in (c, a kept cell) take the same steps until the first must look into
# the far cell: they hold the same heat, and the second holds c where the
# first holds the far value (Ld.step). A frame's spine, the values still to
# take, is a list that the run makes: its far values are read in only at its
# heads (Ld.todo), as a run puts a far value nowhere else.

def Ld.vals(vs: List<&2, nanobend.Val>, +at: Nat, +c: nanobend.Val) -> List<&2, nanobend.Val>:
  match vs:
    case Con{v, rest}:
      Con{exec.Val.load(v, at, c), Ld.vals(rest, at, c)}
    case Nil{}:
      Nil{}

def Ld.todo(v: nanobend.Val, +at: Nat, +c: nanobend.Val) -> nanobend.Val:
  match v:
    case nanobend.VTup{k, x, rest}:
      nanobend.VTup{k, exec.Val.load(x, at, c), Ld.todo(rest, at, c)}
    case v:
      v

def Ld.slot(s: nanobend.Slot, +at: Nat, +c: nanobend.Val) -> nanobend.Slot:
  match s:
    case nanobend.Slot{v, m}:
      nanobend.Slot{exec.Val.load(v, at, c), m}

def Ld.slots(t: nanobend.Trie<nanobend.Slot>, +at: Nat, +c: nanobend.Val) -> nanobend.Trie<nanobend.Slot>:
  match t:
    case nanobend.KOne{k, s}:
      nanobend.KOne{k, Ld.slot(s, at, c)}
    case nanobend.KNode{z, o}:
      nanobend.KNode{Ld.slots(z, at, c), Ld.slots(o, at, c)}
    case nanobend.KNone{}:
      nanobend.KNone{}

def Ld.frame(f: nanobend.Frame, +at: Nat, +c: nanobend.Val) -> nanobend.Frame:
  match f:
    case nanobend.Frame{info, vars, size, todo}:
      nanobend.Frame{info, Ld.slots(vars, at, c), size, Ld.todo(todo, at, c)}

def Ld.step(s: nanobend.Step, +at: Nat, +c: nanobend.Val) -> nanobend.Step:
  match s:
    case nanobend.Walk{t, f, d, o, h}:
      nanobend.Walk{t, Ld.frame(f, at, c), d, o, h}
    case nanobend.Eval{t, n, f, d, o, h}:
      nanobend.Eval{t, n, Ld.frame(f, at, c), d, o, h}
    case nanobend.Give{v, f, o, h}:
      nanobend.Give{exec.Val.load(v, at, c), Ld.frame(f, at, c), o, h}
    case nanobend.Need{k, t, q, w}:
      nanobend.Need{k, t, q, w}

def Ld.wait(w: nanobend.Wait, +at: Nat, +c: nanobend.Val) -> nanobend.Wait:
  match w:
    case nanobend.WOpr2{x, v}:
      nanobend.WOpr2{x, exec.Val.load(v, at, c)}
    case nanobend.WTup2{v}:
      nanobend.WTup2{exec.Val.load(v, at, c)}
    case nanobend.WHand2{v}:
      nanobend.WHand2{exec.Val.load(v, at, c)}
    case nanobend.WBack{f}:
      nanobend.WBack{Ld.frame(f, at, c)}
    case w:
      w

def Ld.waits(ks: List<&2, nanobend.Wait>, +at: Nat, +c: nanobend.Val) -> List<&2, nanobend.Wait>:
  match ks:
    case Con{w, rest}:
      Con{Ld.wait(w, at, c), Ld.waits(rest, at, c)}
    case Nil{}:
      Nil{}

def Ld.parts(p: nanobend.Parts, +at: Nat, +c: nanobend.Val) -> nanobend.Parts:
  match p:
    case nanobend.Parts{x, y, h}:
      nanobend.Parts{exec.Val.load(x, at, c), exec.Val.load(y, at, c), h}

def Ld.signed(s: nanobend.Signed, +at: Nat, +c: nanobend.Val) -> nanobend.Signed:
  match s:
    case nanobend.Signed{v, h}:
      nanobend.Signed{exec.Val.load(v, at, c), h}

def Ld.took(t: nanobend.Took, +at: Nat, +c: nanobend.Val) -> nanobend.Took:
  match t:
    case nanobend.Took{s, vars}:
      nanobend.Took{Ld.slot(s, at, c), Ld.slots(vars, at, c)}

def Ld.dropped(r: nanobend.Dropped, +at: Nat, +c: nanobend.Val) -> nanobend.Dropped:
  match r:
    case nanobend.Dropped{f, vs, o}:
      nanobend.Dropped{Ld.frame(f, at, c), Ld.vals(vs, at, c), o}

# What a kept cell c does as a far value does, where no step looks into it.
def Ld.cell.use(
  c: nanobend.Val, hc: {laws.Val.cell(c) == True{} : Bool}, -P: nanobend.Val -> Type,
  tup: @k: Nat -> @a: nanobend.Val -> @b: nanobend.Val -> P(nanobend.VTup{nanobend.CKept{k}, a, b}),
  inj: @k: Nat -> @x: Bool -> @a: nanobend.Val -> P(nanobend.VInj{nanobend.CKept{k}, x, a})
) -> P(c):
  match c:
    case nanobend.VTup{nanobend.CKept{k}, a, b}:
      tup(k, a, b)
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      inj(k, x, a)
    case nanobend.VTup{nanobend.CBare{}, a, b}:
      Empty.absurd(P(nanobend.VTup{nanobend.CBare{}, a, b}), Bool.clash(hc))
    case nanobend.VTup{nanobend.CBorn{k}, a, b}:
      Empty.absurd(P(nanobend.VTup{nanobend.CBorn{k}, a, b}), Bool.clash(hc))
    case nanobend.VInj{nanobend.CBare{}, x, a}:
      Empty.absurd(P(nanobend.VInj{nanobend.CBare{}, x, a}), Bool.clash(hc))
    case nanobend.VInj{nanobend.CBorn{k}, x, a}:
      Empty.absurd(P(nanobend.VInj{nanobend.CBorn{k}, x, a}), Bool.clash(hc))
    case nanobend.VOne{}:
      Empty.absurd(P(nanobend.VOne{}), Bool.clash(hc))
    case nanobend.VNum{n}:
      Empty.absurd(P(nanobend.VNum{n}), Bool.clash(hc))
    case nanobend.VRow{n, bits, a}:
      Empty.absurd(P(nanobend.VRow{n, bits, a}), Bool.clash(hc))
    case nanobend.VFar{k, t}:
      Empty.absurd(P(nanobend.VFar{k, t}), Bool.clash(hc))

# A far value read in or not, as P sees it: the same, if P holds of it and
# of the cell.
def Ld.far.use(
  +at: Nat, +c: nanobend.Val, +k: Nat, +t: U32, -P: nanobend.Val -> Type,
  yes: P(c), no: P(nanobend.VFar{k, t})
) -> P(exec.Val.load(nanobend.VFar{k, t}, at, c)):
  Bool.case(Nat.is_eq(at, k), b => P(Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t})), e => yes, e => no)

def Ld.cells(v: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Val.cells(v) == nanobend.Val.cells(exec.Val.load(v, at, c)) : Bool}:
  match v:
    case nanobend.VFar{+k, +t}:
      Ld.far.use(at, c, k, t, w => {True{} == nanobend.Val.cells(w) : Bool},
        Ld.cell.use(c, hc, w => {True{} == nanobend.Val.cells(w) : Bool}, k => a => b => {==}, k => x => a => {==}), {==})
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{n}:
      {==}
    case nanobend.VTup{k, a, b}:
      {==}
    case nanobend.VInj{k, x, a}:
      {==}
    case nanobend.VRow{n, bits, a}:
      {==}

def Ld.numb(v: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Val.numb(v) == nanobend.Val.numb(exec.Val.load(v, at, c)) : word.U64}:
  match v:
    case nanobend.VFar{+k, +t}:
      Ld.far.use(at, c, k, t, w => {word.U64.zero() == nanobend.Val.numb(w) : word.U64},
        Ld.cell.use(c, hc, w => {word.U64.zero() == nanobend.Val.numb(w) : word.U64}, k => a => b => {==}, k => x => a => {==}), {==})
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{n}:
      {==}
    case nanobend.VTup{k, a, b}:
      {==}
    case nanobend.VInj{k, x, a}:
      {==}
    case nanobend.VRow{n, bits, a}:
      {==}

def Ld.share(v: nanobend.Val, +m: nanobend.Trie<Nat>, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Val.share(v, m) == nanobend.Val.share(exec.Val.load(v, at, c), m) : nanobend.Trie<Nat>}:
  match v:
    case nanobend.VFar{+k, +t}:
      Ld.far.use(at, c, k, t, w => {m == nanobend.Val.share(w, m) : nanobend.Trie<Nat>},
        Ld.cell.use(c, hc, w => {m == nanobend.Val.share(w, m) : nanobend.Trie<Nat>}, k => a => b => {==}, k => x => a => {==}), {==})
    case nanobend.VInj{nanobend.CBare{}, x, a}:
      Ld.share(a, m, at, c, hc)
    case nanobend.VRow{n, bits, a}:
      Ld.share(a, m, at, c, hc)
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      {==}
    case nanobend.VInj{nanobend.CBorn{k}, x, a}:
      {==}
    case nanobend.VTup{nanobend.CKept{k}, a, b}:
      {==}
    case nanobend.VTup{nanobend.CBorn{k}, a, b}:
      {==}
    case nanobend.VTup{nanobend.CBare{}, a, b}:
      {==}
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{n}:
      {==}

def Ld.bare(n: Nat, +bits: U32, v: nanobend.Val, +at: Nat, +c: nanobend.Val) ->
  {exec.Val.load(nanobend.Val.bare(n, bits, v), at, c) == nanobend.Val.bare(n, bits, exec.Val.load(v, at, c)) : nanobend.Val}:
  match n:
    case 0n:
      {==}
    case 1n+m:
      +k = m
      Ld.bare(k, bits, nanobend.VInj{nanobend.CBare{}, nanobend.Val.bit(bits, k), v}, at, c)

def Ld.flat(v: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {exec.Val.load(nanobend.Val.flat(v), at, c) == nanobend.Val.flat(exec.Val.load(v, at, c)) : nanobend.Val}:
  match v:
    case nanobend.VFar{+k, +t}:
      Ld.far.use(at, c, k, t, w => {w == nanobend.Val.flat(w) : nanobend.Val},
        Ld.cell.use(c, hc, w => {w == nanobend.Val.flat(w) : nanobend.Val}, k => a => b => {==}, k => x => a => {==}), {==})
    case nanobend.VTup{nanobend.CBorn{+k}, +a, +b}:
      %Ld.flat(a, at, c, hc) : {nanobend.VTup{nanobend.CBorn{k}, exec.Val.load(nanobend.Val.flat(a), at, c), exec.Val.load(nanobend.Val.flat(b), at, c)} == nanobend.VTup{nanobend.CBorn{k}, _, nanobend.Val.flat(exec.Val.load(b, at, c))} : nanobend.Val}
      %Ld.flat(b, at, c, hc) : {nanobend.VTup{nanobend.CBorn{k}, exec.Val.load(nanobend.Val.flat(a), at, c), exec.Val.load(nanobend.Val.flat(b), at, c)} == nanobend.VTup{nanobend.CBorn{k}, exec.Val.load(nanobend.Val.flat(a), at, c), _} : nanobend.Val}
      {==}
    case nanobend.VTup{nanobend.CBare{}, +a, +b}:
      %Ld.flat(a, at, c, hc) : {nanobend.VTup{nanobend.CBare{}, exec.Val.load(nanobend.Val.flat(a), at, c), exec.Val.load(nanobend.Val.flat(b), at, c)} == nanobend.VTup{nanobend.CBare{}, _, nanobend.Val.flat(exec.Val.load(b, at, c))} : nanobend.Val}
      %Ld.flat(b, at, c, hc) : {nanobend.VTup{nanobend.CBare{}, exec.Val.load(nanobend.Val.flat(a), at, c), exec.Val.load(nanobend.Val.flat(b), at, c)} == nanobend.VTup{nanobend.CBare{}, exec.Val.load(nanobend.Val.flat(a), at, c), _} : nanobend.Val}
      {==}
    case nanobend.VTup{nanobend.CKept{k}, a, b}:
      {==}
    case nanobend.VInj{nanobend.CBorn{+k}, +x, +a}:
      %Ld.flat(a, at, c, hc) : {nanobend.VInj{nanobend.CBorn{k}, x, exec.Val.load(nanobend.Val.flat(a), at, c)} == nanobend.VInj{nanobend.CBorn{k}, x, _} : nanobend.Val}
      {==}
    case nanobend.VInj{nanobend.CBare{}, +x, +a}:
      %Ld.flat(a, at, c, hc) : {nanobend.VInj{nanobend.CBare{}, x, exec.Val.load(nanobend.Val.flat(a), at, c)} == nanobend.VInj{nanobend.CBare{}, x, _} : nanobend.Val}
      {==}
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      {==}
    case nanobend.VRow{+n, +bits, +a}:
      %Ld.flat(a, at, c, hc) : {exec.Val.load(nanobend.Val.bare(n, bits, nanobend.Val.flat(a)), at, c) == nanobend.Val.bare(n, bits, _) : nanobend.Val}
      Ld.bare(n, bits, nanobend.Val.flat(a), at, c)
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{n}:
      {==}

# An erasure lets go of the same cells: it stops at a far value and at a
# kept cell alike.
def Ld.erase(gas: Nat, vs: List<&2, nanobend.Val>, +n: Nat, +held: Nat, +m: nanobend.Trie<Nat>, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Vals.erase(gas, vs, n, held, m) == nanobend.Vals.erase(gas, Ld.vals(vs, at, c), n, held, m) : nanobend.Gone}:
  match gas vs:
    case 0n vs:
      {==}
    case 1n+g Nil{}:
      {==}
    case 1n+g Con{nanobend.VInj{nanobend.CBare{}, x, a}, rest}:
      +q = g
      Ld.erase(q, Con{a, rest}, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VRow{k, bits, a}, rest}:
      +q = g
      Ld.erase(q, Con{a, rest}, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VInj{nanobend.CBorn{+k}, x, +a}, +rest}:
      +q = g
      Bool.case(Nat.is_eq(nanobend.Holds.get(m, k), 0n),
        b => {nanobend.Vals.erase(q, Bool.pick(List<&2, nanobend.Val>, b, Con{a, rest}, rest), Bool.pick(Nat, b, 1n+n, n), Bool.pick(Nat, b, Nat.sub(held, 1n), held), nanobend.Holds.less(b, m, k, nanobend.Holds.get(m, k)))
          == nanobend.Vals.erase(q, Bool.pick(List<&2, nanobend.Val>, b, Con{exec.Val.load(a, at, c), Ld.vals(rest, at, c)}, Ld.vals(rest, at, c)), Bool.pick(Nat, b, 1n+n, n), Bool.pick(Nat, b, Nat.sub(held, 1n), held), nanobend.Holds.less(b, m, k, nanobend.Holds.get(m, k))) : nanobend.Gone},
        e => Ld.erase(q, Con{a, rest}, 1n+n, Nat.sub(held, 1n), nanobend.Holds.less(True{}, m, k, nanobend.Holds.get(m, k)), at, c, hc),
        e => Ld.erase(q, rest, n, held, nanobend.Holds.less(False{}, m, k, nanobend.Holds.get(m, k)), at, c, hc))
    case 1n+g Con{nanobend.VTup{nanobend.CBorn{+k}, +a, +b}, +rest}:
      +q = g
      Bool.case(Nat.is_eq(nanobend.Holds.get(m, k), 0n),
        y => {nanobend.Vals.erase(q, Bool.pick(List<&2, nanobend.Val>, y, Con{a, Con{b, rest}}, rest), Bool.pick(Nat, y, 1n+n, n), Bool.pick(Nat, y, Nat.sub(held, 1n), held), nanobend.Holds.less(y, m, k, nanobend.Holds.get(m, k)))
          == nanobend.Vals.erase(q, Bool.pick(List<&2, nanobend.Val>, y, Con{exec.Val.load(a, at, c), Con{exec.Val.load(b, at, c), Ld.vals(rest, at, c)}}, Ld.vals(rest, at, c)), Bool.pick(Nat, y, 1n+n, n), Bool.pick(Nat, y, Nat.sub(held, 1n), held), nanobend.Holds.less(y, m, k, nanobend.Holds.get(m, k))) : nanobend.Gone},
        e => Ld.erase(q, Con{a, Con{b, rest}}, 1n+n, Nat.sub(held, 1n), nanobend.Holds.less(True{}, m, k, nanobend.Holds.get(m, k)), at, c, hc),
        e => Ld.erase(q, rest, n, held, nanobend.Holds.less(False{}, m, k, nanobend.Holds.get(m, k)), at, c, hc))
    case 1n+g Con{nanobend.VTup{nanobend.CBare{}, a, b}, rest}:
      +q = g
      Ld.erase(q, rest, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VTup{nanobend.CKept{k}, a, b}, rest}:
      +q = g
      Ld.erase(q, rest, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VInj{nanobend.CKept{k}, x, a}, rest}:
      +q = g
      Ld.erase(q, rest, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VOne{}, rest}:
      +q = g
      Ld.erase(q, rest, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VNum{x}, rest}:
      +q = g
      Ld.erase(q, rest, n, held, m, at, c, hc)
    case 1n+g Con{nanobend.VFar{+k, +t}, +rest}:
      +q = g
      Ld.far.use(at, c, k, t, w => {nanobend.Vals.erase(q, rest, n, held, m) == nanobend.Vals.erase(1n+q, Con{w, Ld.vals(rest, at, c)}, n, held, m) : nanobend.Gone},
        Ld.cell.use(c, hc, w => {nanobend.Vals.erase(q, rest, n, held, m) == nanobend.Vals.erase(1n+q, Con{w, Ld.vals(rest, at, c)}, n, held, m) : nanobend.Gone},
          k => a => b => Ld.erase(q, rest, n, held, m, at, c, hc), k => x => a => Ld.erase(q, rest, n, held, m, at, c, hc)),
        Ld.erase(q, rest, n, held, m, at, c, hc))

def Ld.herase(+gas: Nat, h: nanobend.Heat, vs: List<&2, nanobend.Val>, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Heat.erase(gas, h, vs) == nanobend.Heat.erase(gas, h, Ld.vals(vs, at, c)) : nanobend.Heat}:
  match h:
    case nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      %Ld.erase(gas, vs, 0n, held, many, at, c, hc) : {nanobend.Heat.erase.end(left, cells, peak, most, seen, nanobend.Vals.erase(gas, vs, 0n, held, many)) == nanobend.Heat.erase.end(left, cells, peak, most, seen, _) : nanobend.Heat}
      {==}
    case nanobend.Cold{why}:
      {==}

# The frame's slots: a take and a set with the cell read in.
def Ld.zero(-zero: nanobend.Trie<nanobend.Slot>, t: nanobend.Took, +at: Nat, +c: nanobend.Val) ->
  {Ld.took(nanobend.Slots.zero(zero, t), at, c) == nanobend.Slots.zero(Ld.slots(zero, at, c), Ld.took(t, at, c)) : nanobend.Took}:
  match t:
    case nanobend.Took{s, one}:
      {==}

def Ld.one(-one: nanobend.Trie<nanobend.Slot>, t: nanobend.Took, +at: Nat, +c: nanobend.Val) ->
  {Ld.took(nanobend.Slots.one(one, t), at, c) == nanobend.Slots.one(Ld.slots(one, at, c), Ld.took(t, at, c)) : nanobend.Took}:
  match t:
    case nanobend.Took{s, zero}:
      {==}

def Ld.leaf(hit: Bool, keep: Bool, -k: Nat, -val: nanobend.Val, -mark: U32, +at: Nat, +c: nanobend.Val) ->
  {Ld.took(nanobend.Slots.leaf(hit, keep, k, val, mark), at, c) == nanobend.Slots.leaf(hit, keep, k, exec.Val.load(val, at, c), mark) : nanobend.Took}:
  match hit keep:
    case True{} True{}:
      {==}
    case True{} False{}:
      {==}
    case False{} True{}:
      {==}
    case False{} False{}:
      {==}

def Ld.take(gas: Nat, t: nanobend.Trie<nanobend.Slot>, +k: Nat, odd: Bool, +keep: Bool, +at: Nat, +c: nanobend.Val) ->
  {Ld.took(nanobend.Slots.take(gas, t, k, odd, keep), at, c) == nanobend.Slots.take(gas, Ld.slots(t, at, c), k, odd, keep) : nanobend.Took}:
  match gas t odd:
    case 1n+g nanobend.KNode{+zero, +one} True{}:
      +q = g
      +half = Nat.div(k, 2n)
      %Ld.take(q, one, half, nanobend.Trie.odd(half), keep, at, c) :
        {Ld.took(nanobend.Slots.zero(zero, nanobend.Slots.take(q, one, half, nanobend.Trie.odd(half), keep)), at, c) == nanobend.Slots.zero(Ld.slots(zero, at, c), _) : nanobend.Took}
      Ld.zero(zero, nanobend.Slots.take(q, one, half, nanobend.Trie.odd(half), keep), at, c)
    case 1n+g nanobend.KNode{+zero, +one} False{}:
      +q = g
      +half = Nat.div(k, 2n)
      %Ld.take(q, zero, half, nanobend.Trie.odd(half), keep, at, c) :
        {Ld.took(nanobend.Slots.one(one, nanobend.Slots.take(q, zero, half, nanobend.Trie.odd(half), keep)), at, c) == nanobend.Slots.one(Ld.slots(one, at, c), _) : nanobend.Took}
      Ld.one(one, nanobend.Slots.take(q, zero, half, nanobend.Trie.odd(half), keep), at, c)
    case 0n nanobend.KNode{zero, one} odd:
      {==}
    case _ nanobend.KOne{+k2, nanobend.Slot{val, mark}} odd:
      Ld.leaf(Nat.is_eq(k2, k), keep, k2, val, mark, at, c)
    case _ nanobend.KNone{} odd:
      {==}

def Ld.node(odd: Bool, -mine: nanobend.Trie<nanobend.Slot>, -other: nanobend.Trie<nanobend.Slot>, +at: Nat, +c: nanobend.Val) ->
  {Ld.slots(nanobend.Trie.node(nanobend.Slot, odd, mine, other), at, c) == nanobend.Trie.node(nanobend.Slot, odd, Ld.slots(mine, at, c), Ld.slots(other, at, c)) : nanobend.Trie<nanobend.Slot>}:
  match odd:
    case True{}:
      {==}
    case False{}:
      {==}

def Ld.join(gas: Nat, same: Bool, +odd: Bool, +a: Nat, +x: nanobend.Slot, +b: Nat, +y: nanobend.Slot, +at: Nat, +c: nanobend.Val) ->
  {Ld.slots(nanobend.Trie.join(nanobend.Slot, gas, same, odd, a, x, b, y), at, c) == nanobend.Trie.join(nanobend.Slot, gas, same, odd, a, Ld.slot(x, at, c), b, Ld.slot(y, at, c)) : nanobend.Trie<nanobend.Slot>}:
  match gas same:
    case 1n+g True{}:
      +q = g
      +a2 = Nat.div(a, 2n)
      +b2 = Nat.div(b, 2n)
      %Ld.join(q, nanobend.Trie.same(a2, b2), nanobend.Trie.odd(b2), a2, x, b2, y, at, c) :
        {Ld.slots(nanobend.Trie.node(nanobend.Slot, odd, nanobend.Trie.join(nanobend.Slot, q, nanobend.Trie.same(a2, b2), nanobend.Trie.odd(b2), a2, x, b2, y), nanobend.KNone{}), at, c) == nanobend.Trie.node(nanobend.Slot, odd, _, nanobend.KNone{}) : nanobend.Trie<nanobend.Slot>}
      Ld.node(odd, nanobend.Trie.join(nanobend.Slot, q, nanobend.Trie.same(a2, b2), nanobend.Trie.odd(b2), a2, x, b2, y), nanobend.KNone{}, at, c)
    case 1n+g False{}:
      +q = g
      Ld.node(odd, nanobend.KOne{Nat.div(b, 2n), y}, nanobend.KOne{Nat.div(a, 2n), x}, at, c)
    case 0n same:
      Ld.node(odd, nanobend.KOne{Nat.div(b, 2n), y}, nanobend.KOne{Nat.div(a, 2n), x}, at, c)

def Ld.lset(+gas: Nat, same: Bool, +k2: Nat, +x: nanobend.Slot, +k: Nat, +v: nanobend.Slot, +at: Nat, +c: nanobend.Val) ->
  {Ld.slots(nanobend.Trie.leaf(nanobend.Slot, gas, same, k2, x, k, v), at, c) == nanobend.Trie.leaf(nanobend.Slot, gas, same, k2, Ld.slot(x, at, c), k, Ld.slot(v, at, c)) : nanobend.Trie<nanobend.Slot>}:
  match same:
    case True{}:
      {==}
    case False{}:
      Ld.join(gas, nanobend.Trie.same(k2, k), nanobend.Trie.odd(k), k2, x, k, v, at, c)

def Ld.set(gas: Nat, t: nanobend.Trie<nanobend.Slot>, +k: Nat, odd: Bool, +v: nanobend.Slot, +at: Nat, +c: nanobend.Val) ->
  {Ld.slots(nanobend.Trie.set(nanobend.Slot, gas, t, k, odd, v), at, c) == nanobend.Trie.set(nanobend.Slot, gas, Ld.slots(t, at, c), k, odd, Ld.slot(v, at, c)) : nanobend.Trie<nanobend.Slot>}:
  match gas t odd:
    case 1n+g nanobend.KNode{+zero, +one} True{}:
      +q = g
      +half = Nat.div(k, 2n)
      %Ld.set(q, one, half, nanobend.Trie.odd(half), v, at, c) :
        {Ld.slots(nanobend.KNode{zero, nanobend.Trie.set(nanobend.Slot, q, one, half, nanobend.Trie.odd(half), v)}, at, c) == nanobend.KNode{Ld.slots(zero, at, c), _} : nanobend.Trie<nanobend.Slot>}
      {==}
    case 1n+g nanobend.KNode{+zero, +one} False{}:
      +q = g
      +half = Nat.div(k, 2n)
      %Ld.set(q, zero, half, nanobend.Trie.odd(half), v, at, c) :
        {Ld.slots(nanobend.KNode{nanobend.Trie.set(nanobend.Slot, q, zero, half, nanobend.Trie.odd(half), v), one}, at, c) == nanobend.KNode{_, Ld.slots(one, at, c)} : nanobend.Trie<nanobend.Slot>}
      {==}
    case 0n nanobend.KNode{zero, one} odd:
      {==}
    case +q nanobend.KOne{+k2, +x} odd:
      Ld.lset(q, Nat.is_eq(k2, k), k2, x, k, v, at, c)
    case _ nanobend.KNone{} odd:
      {==}

def Ld.bind(f: nanobend.Frame, +b: U32, +at: Nat, +c: nanobend.Val) ->
  {Ld.frame(nanobend.Frame.bind(f, b), at, c) == nanobend.Frame.bind(Ld.frame(f, at, c), b) : nanobend.Frame}:
  match f:
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{k, +top, +rest}}:
      %Ld.set(nanobend.TRIE_BITS(), vars, U32.to_nat(size), nanobend.Trie.odd(U32.to_nat(size)), nanobend.Slot{top, b}, at, c) :
        {nanobend.Frame{info, Ld.slots(nanobend.Trie.set(nanobend.Slot, nanobend.TRIE_BITS(), vars, U32.to_nat(size), nanobend.Trie.odd(U32.to_nat(size)), nanobend.Slot{top, b}), at, c), (size + 1 : U32), Ld.todo(rest, at, c)}
          == nanobend.Frame{info, _, (size + 1 : U32), Ld.todo(rest, at, c)} : nanobend.Frame}
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VNum{x}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VInj{k, x, a}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VRow{n, bits, a}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VFar{k, t}}:
      {==}

def Ld.pop(f: nanobend.Frame, +at: Nat, +c: nanobend.Val) ->
  {Ld.frame(nanobend.Frame.pop(f), at, c) == nanobend.Frame.pop(Ld.frame(f, at, c)) : nanobend.Frame}:
  match f:
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, top, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VNum{x}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VInj{k, x, a}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VRow{n, bits, a}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VFar{k, t}}:
      {==}

def Ld.use(dup: Bool, h: nanobend.Heat, +v: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Heat.use(dup, h, v) == nanobend.Heat.use(dup, h, exec.Val.load(v, at, c)) : nanobend.Heat}:
  match dup h:
    case True{} nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      %Ld.share(v, many, at, c, hc) : {nanobend.Heat{left, cells, held, peak, nanobend.Val.share(v, many), most, seen} == nanobend.Heat{left, cells, held, peak, _, most, seen} : nanobend.Heat}
      {==}
    case True{} nanobend.Cold{why}:
      {==}
    case False{} h:
      {==}

def Ld.give(dup: Bool, +val: nanobend.Val, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.step(nanobend.Var.give(dup, val, f, o, h), at, c) == nanobend.Var.give(dup, exec.Val.load(val, at, c), Ld.frame(f, at, c), o, h) : nanobend.Step}:
  match dup:
    case True{}:
      +lv = exec.Val.load(val, at, c)
      +cv = nanobend.Val.cells(val)
      %Ld.cells(val, at, c, hc) : {nanobend.Give{lv, Ld.frame(f, at, c), Bool.pick(Nat, cv, Nat.add(o, nanobend.W_STEP()), o), nanobend.Heat.use(cv, h, val)}
        == nanobend.Give{lv, Ld.frame(f, at, c), Bool.pick(Nat, _, Nat.add(o, nanobend.W_STEP()), o), nanobend.Heat.use(_, h, lv)} : nanobend.Step}
      %Ld.use(cv, h, val, at, c, hc) : {nanobend.Give{lv, Ld.frame(f, at, c), Bool.pick(Nat, cv, Nat.add(o, nanobend.W_STEP()), o), nanobend.Heat.use(cv, h, val)}
        == nanobend.Give{lv, Ld.frame(f, at, c), Bool.pick(Nat, cv, Nat.add(o, nanobend.W_STEP()), o), _} : nanobend.Step}
      {==}
    case False{}:
      {==}

def Ld.var_end(+b: Bool, t: nanobend.Took, +info: nanobend.Info, +size: U32, +todo: nanobend.Val, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.step(nanobend.Frame.var.end(b, t, info, size, todo, o, h), at, c) == nanobend.Frame.var.end(b, Ld.took(t, at, c), info, size, Ld.todo(todo, at, c), o, h) : nanobend.Step}:
  match t:
    case nanobend.Took{nanobend.Slot{+val, +mark}, +vars}:
      Ld.give(U32.is_eq(mark, 2) && b, val, nanobend.Frame{info, vars, size, todo}, o, h, at, c, hc)

def Ld.var(+x: U32, +b: Bool, f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.step(nanobend.Frame.var(x, b, f, o, h), at, c) == nanobend.Frame.var(x, b, Ld.frame(f, at, c), o, h) : nanobend.Step}:
  match f:
    case nanobend.Frame{+info, +vars, +size, +todo}:
      +k = U32.to_nat(x)
      %Ld.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b, at, c) :
        {Ld.step(nanobend.Frame.var.end(b, nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b), info, size, todo, o, h), at, c)
          == nanobend.Frame.var.end(b, _, info, size, Ld.todo(todo, at, c), o, h) : nanobend.Step}
      Ld.var_end(b, nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b), info, size, todo, o, h, at, c, hc)

def Ld.eval(t: nanobend.Term, +n: Nat, +f: nanobend.Frame, +d: Nat, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.step(nanobend.Eval.step(t, n, f, d, o, h), at, c) == nanobend.Eval.step(t, n, Ld.frame(f, at, c), d, o, h) : nanobend.Step}:
  match t:
    case nanobend.Var{q, x, b}:
      Ld.var(x, b, f, o, h, at, c, hc)
    case nanobend.Num{q, x}:
      {==}
    case nanobend.One{q}:
      {==}
    case nanobend.Non{}:
      {==}
    case nanobend.Inj{q1, q2, q3}:
      {==}
    case nanobend.Tup{q1, q2, q3}:
      {==}
    case nanobend.Cal{q1, q2, q3, q4}:
      {==}
    case nanobend.Opr{q1, q2, q3, q4}:
      {==}
    case nanobend.Lam{q1, q2, q3, q4}:
      {==}
    case nanobend.Uni{q1, q2}:
      {==}
    case nanobend.Get{q1, q2}:
      {==}
    case nanobend.Mat{q1, q2, q3}:
      {==}
    case nanobend.Bod{q1, q2, q3}:
      {==}
    case nanobend.Sig{q1, q2, q3, q4, q5}:
      {==}

# s2 is s1 with the cell read in, unless s1 must look into a far cell first.
# A step that waits for a far cell k (q: the step that runs again once it is
# read; w: what waits on q), against the step with the cell `at` read in (s2):
# if k is that cell, s2 is q's next, the cell in place: one step less.
def Ld.SN(b: Bool, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +s2: nanobend.Step, +at: Nat, +c: nanobend.Val) -> Type:
  match b:
    case True{}:
      @P: Type -> ({Step.wants(q, at) == False{} : Bool} -> (@g: Nat -> @ks: List<&2, nanobend.Wait> ->
        {nanobend.Term.run(g, s2, Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(nanobend.Wait.onto(w, ks), at, c)) : nanobend.Ran}) -> P) -> P
    case False{}:
      Unit

# A step that waits for the cell `at` (Step.wants) is made by a λ!, a λ{} or a
# row's signs that meet it far, and by no other step (Calm.*).
def Step.wants(s: nanobend.Step, +at: Nat) -> Bool:
  match s:
    case nanobend.Need{+k, t, q, w}:
      Nat.is_eq(at, k)
    case nanobend.Walk{t, f, d, o, h}:
      False{}
    case nanobend.Eval{t, n, f, d, o, h}:
      False{}
    case nanobend.Give{v, f, o, h}:
      False{}

def Calm.give(dup: Bool, +v: nanobend.Val, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Var.give(dup, v, f, o, h), at) == False{} : Bool}:
  match dup:
    case True{}:
      {==}
    case False{}:
      {==}

def Calm.vend(+b: Bool, t: nanobend.Took, +info: nanobend.Info, +size: U32, +todo: nanobend.Val, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Frame.var.end(b, t, info, size, todo, o, h), at) == False{} : Bool}:
  match t:
    case nanobend.Took{nanobend.Slot{+val, +mark}, +vars}:
      Calm.give(U32.is_eq(mark, 2) && b, val, nanobend.Frame{info, vars, size, todo}, o, h, at)

def Calm.var(+x: U32, +b: Bool, f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Frame.var(x, b, f, o, h), at) == False{} : Bool}:
  match f:
    case nanobend.Frame{+info, +vars, +size, +todo}:
      +k = U32.to_nat(x)
      Calm.vend(b, nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), b), info, size, todo, o, h, at)

def Calm.eval(t: nanobend.Term, +n: Nat, +f: nanobend.Frame, +d: Nat, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Eval.step(t, n, f, d, o, h), at) == False{} : Bool}:
  match t:
    case nanobend.Var{q, +x, +b}:
      Calm.var(x, b, f, o, h, at)
    case nanobend.Num{q, x}:
      {==}
    case nanobend.One{q}:
      {==}
    case nanobend.Non{}:
      {==}
    case nanobend.Inj{q1, q2, q3}:
      {==}
    case nanobend.Tup{q1, q2, q3}:
      {==}
    case nanobend.Cal{q1, q2, q3, q4}:
      {==}
    case nanobend.Opr{q1, q2, q3, q4}:
      {==}
    case nanobend.Lam{q1, q2, q3, q4}:
      {==}
    case nanobend.Uni{q1, q2}:
      {==}
    case nanobend.Get{q1, q2}:
      {==}
    case nanobend.Mat{q1, q2, q3}:
      {==}
    case nanobend.Bod{q1, q2, q3}:
      {==}
    case nanobend.Sig{q1, q2, q3, q4, q5}:
      {==}

def Calm.gwalk(-a: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32, -rest: nanobend.Val, -d: Nat, -o: Nat, +at: Nat) -> {Step.wants(nanobend.Get.walk(a, p, info, vars, size, rest, d, o), at) == False{} : Bool}:
  match p:
    case nanobend.Parts{x, y, h}:
      {==}

def Calm.mwalk(-a: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32, -rest: nanobend.Val, -d: Nat, -o: Nat, +at: Nat) -> {Step.wants(nanobend.Mat.walk(a, p, info, vars, size, rest, d, o), at) == False{} : Bool}:
  match p:
    case nanobend.Parts{x, y, h}:
      {==}

def Calm.wrap(gas: Nat, +n: Nat, +room: Nat, s: nanobend.Signed, +bits: U32, +f: nanobend.Frame, +o: Nat, +at: Nat) -> {Step.wants(nanobend.Val.wrap(gas, n, room, s, bits, f, o), at) == False{} : Bool}:
  match gas n room s:
    case 0n 0n room nanobend.Signed{v, h}:
      {==}
    case 1n+g 0n room nanobend.Signed{v, h}:
      {==}
    case 0n 1n+m room nanobend.Signed{v, h}:
      {==}
    case 1n+g 1n+m 0n nanobend.Signed{+v, +h}:
      Calm.wrap(g, m, 19n, nanobend.Val.box(nanobend.Val.bit(bits, m), v, h), nanobend.Val.low(bits, m), f, o, at)
    case 1n+g 1n+m 1n+r nanobend.Signed{+v, +h}:
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      Calm.wrap(g, rest, Nat.sub(room, t), nanobend.Signed{nanobend.VRow{t, U32.shrn(bits, rest), v}, h}, nanobend.Val.low(bits, rest), f, o, at)

def Calm.srow(+v: nanobend.Val, +n: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Val.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), nanobend.Val.row(v)), 64n, Nat.sub(nanobend.CHAIN(), nanobend.Val.row(v))), nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP())), at) == False{} : Bool}:
  Calm.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), nanobend.Val.row(v)), 64n, Nat.sub(nanobend.CHAIN(), nanobend.Val.row(v))), nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()), at)

def Calm.snum(+x: word.U64, +k: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Val.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP())), at) == False{} : Bool}:
  Calm.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP()), at)

def Calm.tup(+a: nanobend.Val, +b: nanobend.Val, +f: nanobend.Frame, +o: Nat, h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Val.tup(a, b, f, o, h), at) == False{} : Bool}:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {==}
    case nanobend.Cold{why}:
      {==}

def Calm.body(+gas: Nat, drop: List<&2, U32>, r: nanobend.Dropped, +a: nanobend.Term, +d: Nat, +h: nanobend.Heat, +at: Nat) -> {Step.wants(nanobend.Body.erase(gas, drop, r, a, d, h), at) == False{} : Bool}:
  match drop r:
    case Nil{} nanobend.Dropped{f, vs, o}:
      {==}
    case Con{+i, +rest} r:
      Calm.body(gas, rest, nanobend.Body.drop(i, r), a, d, h, at)

# Not waiting for the cell `at`: a step's relation as Ld.step's.
def Ld.SN.no(b: Bool, -q: nanobend.Step, -w: List<&2, nanobend.Wait>, -s2: nanobend.Step, +at: Nat, +c: nanobend.Val, h: {b == False{} : Bool}) -> Ld.SN(b, q, w, s2, at, c):
  match b:
    case True{}:
      Empty.absurd(Ld.SN(True{}, q, w, s2, at, c), Bool.clash(Equal.flip(Bool, True{}, False{}, h)))
    case False{}:
      Unit{}

def Ld.S(s1: nanobend.Step, +s2: nanobend.Step, +at: Nat, +c: nanobend.Val) -> Type:
  match s1:
    case nanobend.Need{+k, t, q, w}:
      Ld.SN(Nat.is_eq(at, k), q, w, s2, at, c)
    case nanobend.Walk{t, f, d, o, h}:
      {Ld.step(nanobend.Walk{t, f, d, o, h}, at, c) == s2 : nanobend.Step}
    case nanobend.Eval{t, n, f, d, o, h}:
      {Ld.step(nanobend.Eval{t, n, f, d, o, h}, at, c) == s2 : nanobend.Step}
    case nanobend.Give{v, f, o, h}:
      {Ld.step(nanobend.Give{v, f, o, h}, at, c) == s2 : nanobend.Step}

def Ld.S.eq(s1: nanobend.Step, -s2: nanobend.Step, +at: Nat, +c: nanobend.Val, hn: {Step.wants(s1, at) == False{} : Bool}, e: {Ld.step(s1, at, c) == s2 : nanobend.Step}) -> Ld.S(s1, s2, at, c):
  match s1:
    case nanobend.Need{+k, +t, +q, +w}:
      Ld.SN.no(Nat.is_eq(at, k), q, w, s2, at, c, hn)
    case nanobend.Walk{t, f, d, o, h}:
      e
    case nanobend.Eval{t, n, f, d, o, h}:
      e
    case nanobend.Give{v, f, o, h}:
      e

# A cell's read: its parts with the cell read in, the same heat.
def Ld.share2(+x: nanobend.Val, +y: nanobend.Val, +m: nanobend.Trie<Nat>, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {nanobend.Val.share(y, nanobend.Val.share(x, m)) == nanobend.Val.share(exec.Val.load(y, at, c), nanobend.Val.share(exec.Val.load(x, at, c), m)) : nanobend.Trie<Nat>}:
  %Ld.share(x, m, at, c, hc) : {nanobend.Val.share(y, nanobend.Val.share(x, m)) == nanobend.Val.share(exec.Val.load(y, at, c), _) : nanobend.Trie<Nat>}
  Ld.share(y, nanobend.Val.share(x, m), at, c, hc)

def Ld.take_end(alone: Bool, +x: nanobend.Val, +y: nanobend.Val, +k: Nat, +more: Nat, +left: Nat, +cells: Nat, +held: Nat, +peak: Nat, +many: nanobend.Trie<Nat>, +most: Nat, +seen: nanobend.Seen, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.parts(nanobend.Heat.take.end(alone, x, y, k, more, left, cells, held, peak, many, most, seen), at, c) == nanobend.Heat.take.end(alone, exec.Val.load(x, at, c), exec.Val.load(y, at, c), k, more, left, cells, held, peak, many, most, seen) : nanobend.Parts}:
  match alone:
    case True{}:
      {==}
    case False{}:
      +m = nanobend.Holds.set(many, k, Nat.sub(more, 1n))
      +w = nanobend.Rung.work(peak)
      %Ld.share2(x, y, m, at, c, hc) : {nanobend.Parts{exec.Val.load(x, at, c), exec.Val.load(y, at, c), nanobend.Heat.cut(left, w, nanobend.Heat{Nat.sub(left, w), cells, held, peak, nanobend.Val.share(y, nanobend.Val.share(x, m)), most, seen})}
        == nanobend.Parts{exec.Val.load(x, at, c), exec.Val.load(y, at, c), nanobend.Heat.cut(left, w, nanobend.Heat{Nat.sub(left, w), cells, held, peak, _, most, seen})} : nanobend.Parts}
      {==}

def Ld.read(cell: nanobend.Cell, +x: nanobend.Val, +y: nanobend.Val, h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.parts(nanobend.Heat.took(cell, x, y, h), at, c) == nanobend.Heat.took(cell, exec.Val.load(x, at, c), exec.Val.load(y, at, c), h) : nanobend.Parts}:
  match cell h:
    case nanobend.CKept{k} h:
      {==}
    case nanobend.CBare{} h:
      {==}
    case nanobend.CBorn{+k} nanobend.Cold{why}:
      {==}
    case nanobend.CBorn{+k} nanobend.Heat{+left, +cells, +held, +peak, +many, +most, +seen}:
      +more = nanobend.Holds.get(many, k)
      Ld.take_end(Nat.is_eq(more, 0n), x, y, k, more, left, cells, held, peak, many, most, seen, at, c, hc)

def Ld.arm(none: Bool, +info: nanobend.Info, +x: Bool, +cell: nanobend.Cell, +v: nanobend.Val, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.parts(nanobend.Heat.arm(none, info, x, cell, v, h), at, c) == nanobend.Heat.arm(none, info, x, cell, exec.Val.load(v, at, c), h) : nanobend.Parts}:
  match none:
    case True{}:
      {==}
    case False{}:
      Ld.read(cell, v, nanobend.VOne{}, h, at, c, hc)

def Ld.rows(m: Nat, +bits: U32, +a: nanobend.Val, +at: Nat, +c: nanobend.Val) ->
  {exec.Val.load(nanobend.Val.rows(m, bits, a), at, c) == nanobend.Val.rows(m, bits, exec.Val.load(a, at, c)) : nanobend.Val}:
  match m:
    case 0n:
      {==}
    case 1n+k:
      {==}

def Ld.peel(n: Nat, +bits: U32, +v: nanobend.Val, +at: Nat, +c: nanobend.Val) ->
  {exec.Val.load(nanobend.Val.peel(n, bits, v), at, c) == nanobend.Val.peel(n, bits, exec.Val.load(v, at, c)) : nanobend.Val}:
  match n:
    case 0n:
      {==}
    case 1n+m:
      Ld.rows(m, U32.shr(bits), v, at, c)

def Ld.gwalk(-a: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32, -rest: nanobend.Val, -d: Nat, -o: Nat, +at: Nat, +c: nanobend.Val) ->
  {Ld.step(nanobend.Get.walk(a, p, info, vars, size, rest, d, o), at, c) == nanobend.Get.walk(a, Ld.parts(p, at, c), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o) : nanobend.Step}:
  match p:
    case nanobend.Parts{x, y, h}:
      {==}

def Ld.mwalk(-a: nanobend.Term, p: nanobend.Parts, -info: nanobend.Info, -vars: nanobend.Trie<nanobend.Slot>, -size: U32, -rest: nanobend.Val, -d: Nat, -o: Nat, +at: Nat, +c: nanobend.Val) ->
  {Ld.step(nanobend.Mat.walk(a, p, info, vars, size, rest, d, o), at, c) == nanobend.Mat.walk(a, Ld.parts(p, at, c), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o) : nanobend.Step}:
  match p:
    case nanobend.Parts{x, y, h}:
      {==}

# A heat that is not cold: a step with it runs.
def Ld.hot(h: nanobend.Heat) -> Type:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      Unit
    case nanobend.Cold{why}:
      Empty

# A get that met the cell `at` far, its step run again with the cell in place
# (Fun.resume's): one step behind the run that had it in memory.
def Ld.get.far(+q: U32, +a: nanobend.Term, +info: nanobend.Info, +ls: nanobend.Trie<nanobend.Slot>, +size: U32, +k: nanobend.Cell, +lr: nanobend.Val, +d: Nat, +o: Nat, h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Get.step(q, a, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Get{q, a}, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h}, c), Ld.waits(ks, at, c)) : nanobend.Ran}:
  match h:
    case nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}:
      Ld.cell.use(c, hc, x => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Get.step(q, a, nanobend.Frame{info, ls, size, nanobend.VTup{k, x, lr}}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Get{q, a}, nanobend.Frame{info, ls, size, nanobend.VTup{k, nanobend.Val.fill(x, x), lr}}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(ks, at, c)) : nanobend.Ran},
        kk => ca => cb => g => ks => {==},
        kk => cx => ca => g => ks => {==})
    case nanobend.Cold{+why}:
      Empty.absurd(@g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Get.step(q, a, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, nanobend.Cold{why}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Get{q, a}, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, nanobend.Cold{why}}, c), Ld.waits(ks, at, c)) : nanobend.Ran}, hh)

# A mat that met the cell `at` far, its step run again with the cell in place
# (Fun.resume's): one step behind the run that had it in memory.
def Ld.mat.far(+q: U32, +a: nanobend.Term, +b: nanobend.Term, +info: nanobend.Info, +ls: nanobend.Trie<nanobend.Slot>, +size: U32, +k: nanobend.Cell, +lr: nanobend.Val, +d: Nat, +o: Nat, h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Mat.step(q, a, b, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Mat{q, a, b}, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h}, c), Ld.waits(ks, at, c)) : nanobend.Ran}:
  match h:
    case nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}:
      Ld.cell.use(c, hc, x => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Mat.step(q, a, b, nanobend.Frame{info, ls, size, nanobend.VTup{k, x, lr}}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Walk{nanobend.Mat{q, a, b}, nanobend.Frame{info, ls, size, nanobend.VTup{k, nanobend.Val.fill(x, x), lr}}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(ks, at, c)) : nanobend.Ran},
        kk => ca => cb => g => ks => {==},
        kk => cx => ca => g => ks => {==})
    case nanobend.Cold{+why}:
      Empty.absurd(@g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Mat.step(q, a, b, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, nanobend.Cold{why}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Mat{q, a, b}, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, nanobend.Cold{why}}, c), Ld.waits(ks, at, c)) : nanobend.Ran}, hh)


def Ld.get(+q: U32, +a: nanobend.Term, f: nanobend.Frame, +d: Nat, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  Ld.S(nanobend.Get.step(q, a, f, d, o, h), nanobend.Get.step(q, a, Ld.frame(f, at, c), d, o, h), at, c):
  match f:
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{k, nanobend.VTup{+cell, +x, +y}, +rest}}:
      +o2 = Nat.add(o, nanobend.W_STEP())
      %Ld.read(cell, x, y, h, at, c, hc) : Ld.S(nanobend.Get.walk(a, nanobend.Heat.took(cell, x, y, h), info, vars, size, rest, d, o2),
        nanobend.Get.walk(a, _, info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c)
      Ld.S.eq(nanobend.Get.walk(a, nanobend.Heat.took(cell, x, y, h), info, vars, size, rest, d, o2),
        nanobend.Get.walk(a, Ld.parts(nanobend.Heat.took(cell, x, y, h), at, c), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c, Calm.gwalk(a, nanobend.Heat.took(cell, x, y, h), info, vars, size, rest, d, o2, at),
        Ld.gwalk(a, nanobend.Heat.took(cell, x, y, h), info, vars, size, rest, d, o2, at, c))
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{+k, nanobend.VFar{+t1, +t2}, +rest}}:
      +ls = Ld.slots(vars, at, c)
      +lr = Ld.todo(rest, at, c)
      +nq = {nanobend.Walk{nanobend.Get{q, a}, nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VFar{t1, t2}, rest}}, d, o, h} : nanobend.Step}
      Bool.case(Nat.is_eq(at, t1),
        b => Ld.SN(b, nq, Nil{}, nanobend.Get.step(q, a, nanobend.Frame{info, ls, size, nanobend.VTup{k, Bool.pick(nanobend.Val, b, c, nanobend.VFar{t1, t2}), lr}}, d, o, h), at, c),
        e => PP => kk => kk({==}, Equal.move(Bool, b => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Get.step(q, a, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Get{q, a}, nanobend.Frame{info, ls, size, nanobend.VTup{k, Bool.pick(nanobend.Val, b, c, nanobend.VFar{t1, t2}), lr}}, d, o, h}, c), Ld.waits(ks, at, c)) : nanobend.Ran},
          True{}, Nat.is_eq(at, t1), e, Ld.get.far(q, a, info, ls, size, k, lr, d, o, h, at, c, hc, hh))),
        e => Unit{})
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VOne{}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VNum{x}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VInj{r1, r2, r3}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VRow{r1, r2, r3}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VNum{x}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VInj{r1, r2, r3}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VRow{r1, r2, r3}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VFar{r1, r2}}:
      {==}

def Ld.mat(+q: U32, +a: nanobend.Term, +b: nanobend.Term, f: nanobend.Frame, +d: Nat, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  Ld.S(nanobend.Mat.step(q, a, b, f, d, o, h), nanobend.Mat.step(q, a, b, Ld.frame(f, at, c), d, o, h), at, c):
  match f:
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{+k, nanobend.VFar{+t1, +t2}, +rest}}:
      +ls = Ld.slots(vars, at, c)
      +lr = Ld.todo(rest, at, c)
      +nq = {nanobend.Walk{nanobend.Mat{q, a, b}, nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VFar{t1, t2}, rest}}, d, o, h} : nanobend.Step}
      Bool.case(Nat.is_eq(at, t1),
        bb => Ld.SN(bb, nq, Nil{}, nanobend.Mat.step(q, a, b, nanobend.Frame{info, ls, size, nanobend.VTup{k, Bool.pick(nanobend.Val, bb, c, nanobend.VFar{t1, t2}), lr}}, d, o, h), at, c),
        e => PP => kk => kk({==}, Equal.move(Bool, bb => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Mat.step(q, a, b, nanobend.Frame{info, ls, size, nanobend.VTup{k, c, lr}}, d, o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Step.fill(nanobend.Walk{nanobend.Mat{q, a, b}, nanobend.Frame{info, ls, size, nanobend.VTup{k, Bool.pick(nanobend.Val, bb, c, nanobend.VFar{t1, t2}), lr}}, d, o, h}, c), Ld.waits(ks, at, c)) : nanobend.Ran},
          True{}, Nat.is_eq(at, t1), e, Ld.mat.far(q, a, b, info, ls, size, k, lr, d, o, h, at, c, hc, hh))),
        e => Unit{})
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{k, nanobend.VInj{+cell, +x, +v}, +rest}}:
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +none = nanobend.Term.is_non(arm)
      +o2 = Nat.add(o, nanobend.W_MAT())
      %Ld.arm(none, info, x, cell, v, h, at, c, hc) : Ld.S(nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, cell, v, h), info, vars, size, rest, d, o2),
        nanobend.Mat.walk(arm, _, info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c)
      Ld.S.eq(nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, cell, v, h), info, vars, size, rest, d, o2),
        nanobend.Mat.walk(arm, Ld.parts(nanobend.Heat.arm(none, info, x, cell, v, h), at, c), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c, Calm.mwalk(arm, nanobend.Heat.arm(none, info, x, cell, v, h), info, vars, size, rest, d, o2, at),
        Ld.mwalk(arm, nanobend.Heat.arm(none, info, x, cell, v, h), info, vars, size, rest, d, o2, at, c))
    case nanobend.Frame{+info, +vars, +size, nanobend.VTup{k, nanobend.VRow{+n, +bits, +v}, +rest}}:
      +x = nanobend.Val.bit(bits, 0n)
      +arm = Bool.pick(nanobend.Term, x, b, a)
      +none = nanobend.Term.is_non(arm)
      +o2 = Nat.add(o, nanobend.W_MAT())
      +w = nanobend.Val.peel(n, bits, v)
      %Ld.peel(n, bits, v, at, c) : Ld.S(nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), info, vars, size, rest, d, o2),
        nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, _, h), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c)
      %Ld.arm(none, info, x, nanobend.CBare{}, w, h, at, c, hc) : Ld.S(nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), info, vars, size, rest, d, o2),
        nanobend.Mat.walk(arm, _, info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c)
      Ld.S.eq(nanobend.Mat.walk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), info, vars, size, rest, d, o2),
        nanobend.Mat.walk(arm, Ld.parts(nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), at, c), info, Ld.slots(vars, at, c), size, Ld.todo(rest, at, c), d, o2), at, c, Calm.mwalk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), info, vars, size, rest, d, o2, at),
        Ld.mwalk(arm, nanobend.Heat.arm(none, info, x, nanobend.CBare{}, w, h), info, vars, size, rest, d, o2, at, c))
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VOne{}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VNum{x}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VTup{k, nanobend.VTup{r1, r2, r3}, rest}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VOne{}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VNum{x}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VInj{r1, r2, r3}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VRow{r1, r2, r3}}:
      {==}
    case nanobend.Frame{info, vars, size, nanobend.VFar{r1, r2}}:
      {==}

def Ld.tup(+a: nanobend.Val, +b: nanobend.Val, +f: nanobend.Frame, +o: Nat, h: nanobend.Heat, +at: Nat, +c: nanobend.Val) ->
  {Ld.step(nanobend.Val.tup(a, b, f, o, h), at, c) == nanobend.Val.tup(exec.Val.load(a, at, c), exec.Val.load(b, at, c), Ld.frame(f, at, c), o, h) : nanobend.Step}:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {==}
    case nanobend.Cold{why}:
      {==}

def Ld.box(+x: Bool, +v: nanobend.Val, h: nanobend.Heat, +at: Nat, +c: nanobend.Val) ->
  {Ld.signed(nanobend.Val.box(x, v, h), at, c) == nanobend.Val.box(x, exec.Val.load(v, at, c), h) : nanobend.Signed}:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      {==}
    case nanobend.Cold{why}:
      {==}

def Ld.wrap(gas: Nat, +n: Nat, +room: Nat, s: nanobend.Signed, +bits: U32, +f: nanobend.Frame, +o: Nat, +at: Nat, +c: nanobend.Val) ->
  {Ld.step(nanobend.Val.wrap(gas, n, room, s, bits, f, o), at, c) == nanobend.Val.wrap(gas, n, room, Ld.signed(s, at, c), bits, Ld.frame(f, at, c), o) : nanobend.Step}:
  match gas n room s:
    case 0n 0n room nanobend.Signed{v, h}:
      {==}
    case 1n+g 0n room nanobend.Signed{v, h}:
      {==}
    case 0n 1n+m room nanobend.Signed{v, h}:
      {==}
    case 1n+g 1n+m 0n nanobend.Signed{+v, +h}:
      +q = g
      +k = m
      %Ld.box(nanobend.Val.bit(bits, k), v, h, at, c) : {Ld.step(nanobend.Val.wrap(q, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), v, h), nanobend.Val.low(bits, k), f, o), at, c)
        == nanobend.Val.wrap(q, k, 19n, _, nanobend.Val.low(bits, k), Ld.frame(f, at, c), o) : nanobend.Step}
      Ld.wrap(q, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), v, h), nanobend.Val.low(bits, k), f, o, at, c)
    case 1n+g 1n+m 1n+r nanobend.Signed{+v, +h}:
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      Ld.wrap(g, rest, Nat.sub(room, t), nanobend.Signed{nanobend.VRow{t, U32.shrn(bits, rest), v}, h}, nanobend.Val.low(bits, rest), f, o, at, c)

# A row's signs over a value: the value's core and the signs to its first
# cell are the same, unless the core is far (then the step stops for it).
def Ld.notfar(v: nanobend.Val) -> Bool:
  match v:
    case nanobend.VFar{k, t}:
      False{}
    case nanobend.VOne{}:
      True{}
    case nanobend.VNum{n}:
      True{}
    case nanobend.VTup{k, a, b}:
      True{}
    case nanobend.VInj{k, x, a}:
      True{}
    case nanobend.VRow{n, bits, a}:
      True{}

def Ld.C(c1: nanobend.Val, +c2: nanobend.Val, +at: Nat, +c: nanobend.Val) -> Type:
  match c1:
    case nanobend.VFar{k, t}:
      Unit
    case nanobend.VOne{}:
      {exec.Val.load(nanobend.VOne{}, at, c) == c2 : nanobend.Val}
    case nanobend.VNum{n}:
      {exec.Val.load(nanobend.VNum{n}, at, c) == c2 : nanobend.Val}
    case nanobend.VTup{k, a, b}:
      {exec.Val.load(nanobend.VTup{k, a, b}, at, c) == c2 : nanobend.Val}
    case nanobend.VInj{k, x, a}:
      {exec.Val.load(nanobend.VInj{k, x, a}, at, c) == c2 : nanobend.Val}
    case nanobend.VRow{n, bits, a}:
      {exec.Val.load(nanobend.VRow{n, bits, a}, at, c) == c2 : nanobend.Val}

def Ld.core(v: nanobend.Val, +at: Nat, +c: nanobend.Val) -> Ld.C(nanobend.Val.core(v), nanobend.Val.core(exec.Val.load(v, at, c)), at, c):
  match v:
    case nanobend.VInj{nanobend.CBare{}, x, a}:
      Ld.core(a, at, c)
    case nanobend.VRow{n, bits, a}:
      Ld.core(a, at, c)
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      {==}
    case nanobend.VInj{nanobend.CBorn{k}, x, a}:
      {==}
    case nanobend.VTup{k, a, b}:
      {==}
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{n}:
      {==}
    case nanobend.VFar{k, t}:
      Unit{}

def Ld.rowgo(k: Nat, v: nanobend.Val, +n: Nat, +at: Nat, +c: nanobend.Val, +hn: {Ld.notfar(nanobend.Val.core(v)) == True{} : Bool}) ->
  {nanobend.Val.row.go(k, v, n) == nanobend.Val.row.go(k, exec.Val.load(v, at, c), n) : Nat}:
  match k v:
    case 1n+g nanobend.VInj{nanobend.CBare{}, x, a}:
      Ld.rowgo(g, a, 1n+n, at, c, hn)
    case 1n+g nanobend.VRow{m, bits, a}:
      Ld.rowgo(g, a, Nat.add(m, n), at, c, hn)
    case 1n+g nanobend.VInj{nanobend.CKept{j}, x, a}:
      {==}
    case 1n+g nanobend.VInj{nanobend.CBorn{j}, x, a}:
      {==}
    case 1n+g nanobend.VTup{j, a, b}:
      {==}
    case 1n+g nanobend.VOne{}:
      {==}
    case 1n+g nanobend.VNum{x}:
      {==}
    case 1n+g nanobend.VFar{+j, +t}:
      Empty.absurd({n == nanobend.Val.row.go(1n+g, exec.Val.load(nanobend.VFar{j, t}, at, c), n) : Nat}, Bool.clash(hn))
    case 0n v:
      {==}

# A cell's read in its own place: no top part to fill.
def Ld.fillc(c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) -> {nanobend.Val.fill(c, c) == c : nanobend.Val}:
  Ld.cell.use(c, hc, x => {nanobend.Val.fill(x, x) == x : nanobend.Val}, k => a => b => {==}, k => x => a => {==})

# A value whose core is the far cell `at`, read in, then the cell put in
# its core again (Val.fill): the same.
def Ld.FV(cv: nanobend.Val, +v: nanobend.Val, +at: Nat, +c: nanobend.Val) -> Type:
  match cv:
    case nanobend.VFar{+k, t}:
      {True{} == Nat.is_eq(at, k) : Bool} -> {nanobend.Val.fill(exec.Val.load(v, at, c), c) == exec.Val.load(v, at, c) : nanobend.Val}
    case nanobend.VOne{}:
      Unit
    case nanobend.VNum{q1}:
      Unit
    case nanobend.VTup{q1, q2, q3}:
      Unit
    case nanobend.VInj{q1, q2, q3}:
      Unit
    case nanobend.VRow{q1, q2, q3}:
      Unit

def Ld.fillv.inj(cv: nanobend.Val, +x: Bool, +a: nanobend.Val, +at: Nat, +c: nanobend.Val, h: Ld.FV(cv, a, at, c)) -> Ld.FV(cv, nanobend.VInj{nanobend.CBare{}, x, a}, at, c):
  match cv:
    case nanobend.VFar{+k, +t}:
      e => Equal.move(nanobend.Val, y => {nanobend.VInj{nanobend.CBare{}, x, y} == nanobend.VInj{nanobend.CBare{}, x, exec.Val.load(a, at, c)} : nanobend.Val}, exec.Val.load(a, at, c), nanobend.Val.fill(exec.Val.load(a, at, c), c), Equal.flip(nanobend.Val, nanobend.Val.fill(exec.Val.load(a, at, c), c), exec.Val.load(a, at, c), h(e)), {==})
    case nanobend.VOne{}:
      Unit{}
    case nanobend.VNum{q1}:
      Unit{}
    case nanobend.VTup{q1, q2, q3}:
      Unit{}
    case nanobend.VInj{q1, q2, q3}:
      Unit{}
    case nanobend.VRow{q1, q2, q3}:
      Unit{}

def Ld.fillv.row(cv: nanobend.Val, +m: Nat, +bits: U32, +a: nanobend.Val, +at: Nat, +c: nanobend.Val, h: Ld.FV(cv, a, at, c)) -> Ld.FV(cv, nanobend.VRow{m, bits, a}, at, c):
  match cv:
    case nanobend.VFar{+k, +t}:
      e => Equal.move(nanobend.Val, y => {nanobend.VRow{m, bits, y} == nanobend.VRow{m, bits, exec.Val.load(a, at, c)} : nanobend.Val}, exec.Val.load(a, at, c), nanobend.Val.fill(exec.Val.load(a, at, c), c), Equal.flip(nanobend.Val, nanobend.Val.fill(exec.Val.load(a, at, c), c), exec.Val.load(a, at, c), h(e)), {==})
    case nanobend.VOne{}:
      Unit{}
    case nanobend.VNum{q1}:
      Unit{}
    case nanobend.VTup{q1, q2, q3}:
      Unit{}
    case nanobend.VInj{q1, q2, q3}:
      Unit{}
    case nanobend.VRow{q1, q2, q3}:
      Unit{}

def Ld.fillv(v: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) -> Ld.FV(nanobend.Val.core(v), v, at, c):
  match v:
    case nanobend.VInj{nanobend.CBare{}, +x, +a}:
      Ld.fillv.inj(nanobend.Val.core(a), x, a, at, c, Ld.fillv(a, at, c, hc))
    case nanobend.VRow{+m, +bits, +a}:
      Ld.fillv.row(nanobend.Val.core(a), m, bits, a, at, c, Ld.fillv(a, at, c, hc))
    case nanobend.VFar{+k, +t}:
      e => Equal.move(Bool, b => {nanobend.Val.fill(Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t}), c) == Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t}) : nanobend.Val}, True{}, Nat.is_eq(at, k), e, Ld.fillc(c, hc))
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      Unit{}
    case nanobend.VInj{nanobend.CBorn{k}, x, a}:
      Unit{}
    case nanobend.VTup{k, a, b}:
      Unit{}
    case nanobend.VOne{}:
      Unit{}
    case nanobend.VNum{n}:
      Unit{}

# A row's signs over the far cell `at` itself, the step run again with it in
# place: one step behind the run that had it in memory.
def Ld.sig.far(+n: Nat, +bits: U32, +lf: nanobend.Frame, +o: Nat, h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs(c, n, bits, lf, o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(c, c), lf, o, h}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran}:
  match h:
    case nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}:
      Ld.cell.use(c, hc, x => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs(x, n, bits, lf, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(x, x), lf, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran},
        kk => ca => cb => g => ks => {==},
        kk => cx => ca => g => ks => {==})
    case nanobend.Cold{+why}:
      Empty.absurd(@g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs(c, n, bits, lf, o, nanobend.Cold{why}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(c, c), lf, o, nanobend.Cold{why}}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran}, hh)

def Ld.srow2(+v: nanobend.Val, +n: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val,
  hr: {nanobend.Val.row(v) == nanobend.Val.row(exec.Val.load(v, at, c)) : Nat}) ->
  {Ld.step(nanobend.Val.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), nanobend.Val.row(v)), 64n, Nat.sub(nanobend.CHAIN(), nanobend.Val.row(v))), nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP())), at, c)
    == nanobend.Val.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), nanobend.Val.row(exec.Val.load(v, at, c))), 64n, Nat.sub(nanobend.CHAIN(), nanobend.Val.row(exec.Val.load(v, at, c)))), nanobend.Signed{exec.Val.load(v, at, c), h}, bits, Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP())) : nanobend.Step}:
  +k = nanobend.Val.row(v)
  %hr : {Ld.step(nanobend.Val.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k)), nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP())), at, c)
    == nanobend.Val.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), _), 64n, Nat.sub(nanobend.CHAIN(), _)), nanobend.Signed{exec.Val.load(v, at, c), h}, bits, Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP())) : nanobend.Step}
  Ld.wrap(64n, n, Bool.pick(Nat, Nat.is_lt(nanobend.CHAIN(), k), 64n, Nat.sub(nanobend.CHAIN(), k)), nanobend.Signed{v, h}, bits, f, Nat.add(o, nanobend.W_STEP()), at, c)

# A row's signs over a value whose core is the far cell `at`, the step run
# again with it in place: one step behind the run that had it in memory.
def Ld.srow.far(+c2: nanobend.Val, +v: nanobend.Val, +n: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, h: nanobend.Heat, +at: Nat, +c: nanobend.Val,
  hf: {nanobend.Val.fill(exec.Val.load(v, at, c), c) == exec.Val.load(v, at, c) : nanobend.Val}, hs: {nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h) == nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h) : nanobend.Step}, hh: Ld.hot(h)) ->
  @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(exec.Val.load(v, at, c), c), Ld.frame(f, at, c), o, h}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran}:
  match h:
    case nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}:
      g => ks =>
        Equal.move(nanobend.Val, y => {nanobend.Term.run(g, nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) == nanobend.Term.run(g, nanobend.Val.signs(y, n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) : nanobend.Ran},
          exec.Val.load(v, at, c), nanobend.Val.fill(exec.Val.load(v, at, c), c), Equal.flip(nanobend.Val, nanobend.Val.fill(exec.Val.load(v, at, c), c), exec.Val.load(v, at, c), hf),
          Equal.move(nanobend.Step, z => {nanobend.Term.run(g, nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Ld.waits(ks, at, c)) == nanobend.Term.run(g, z, Ld.waits(ks, at, c)) : nanobend.Ran},
            nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}),
            Equal.flip(nanobend.Step, nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), hs), {==}))
    case nanobend.Cold{+why}:
      Empty.absurd(@g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Cold{why}), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(exec.Val.load(v, at, c), c), Ld.frame(f, at, c), o, nanobend.Cold{why}}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran}, hh)

def Ld.srow(c1: nanobend.Val, +c2: nanobend.Val, +v: nanobend.Val, +n: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val,
  hc1: Ld.C(c1, c2, at, c), hr: {Ld.notfar(c1) == True{} : Bool} -> {nanobend.Val.row(v) == nanobend.Val.row(exec.Val.load(v, at, c)) : Nat},
  hf: Ld.FV(c1, v, at, c), hs: {nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h) == nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h) : nanobend.Step}, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  Ld.S(nanobend.Val.signs.row(c1, v, n, bits, f, o, h), nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c):
  match c1:
    case nanobend.VFar{+k, +t}:
      Bool.case(Nat.is_eq(at, k),
        b => Ld.SN(b, nanobend.Give{v, f, o, h}, Con{nanobend.WRow{n, bits}, Nil{}}, nanobend.Val.signs.row(c2, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c),
        e => PP => kk => kk({==}, Ld.srow.far(c2, v, n, bits, f, o, h, at, c, hf(e), hs, hh)),
        e => Unit{})
    case nanobend.VOne{}:
      %hc1 : Ld.S(nanobend.Val.signs.row(nanobend.VOne{}, v, n, bits, f, o, h), nanobend.Val.signs.row(_, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c)
      Ld.S.eq(nanobend.Val.signs.row(nanobend.VOne{}, v, n, bits, f, o, h), nanobend.Val.signs.row(nanobend.VOne{}, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c, Calm.srow(v, n, bits, f, o, h, at), Ld.srow2(v, n, bits, f, o, h, at, c, hr({==})))
    case nanobend.VNum{+x}:
      %hc1 : Ld.S(nanobend.Val.signs.row(nanobend.VNum{x}, v, n, bits, f, o, h), nanobend.Val.signs.row(_, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c)
      Ld.S.eq(nanobend.Val.signs.row(nanobend.VNum{x}, v, n, bits, f, o, h), nanobend.Val.signs.row(nanobend.VNum{x}, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c, Calm.srow(v, n, bits, f, o, h, at), Ld.srow2(v, n, bits, f, o, h, at, c, hr({==})))
    case nanobend.VTup{+k, +a, +b}:
      %hc1 : Ld.S(nanobend.Val.signs.row(nanobend.VTup{k, a, b}, v, n, bits, f, o, h), nanobend.Val.signs.row(_, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c)
      Ld.S.eq(nanobend.Val.signs.row(nanobend.VTup{k, a, b}, v, n, bits, f, o, h), nanobend.Val.signs.row(exec.Val.load(nanobend.VTup{k, a, b}, at, c), exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c, Calm.srow(v, n, bits, f, o, h, at), Ld.srow2(v, n, bits, f, o, h, at, c, hr({==})))
    case nanobend.VInj{+k, +x, +a}:
      %hc1 : Ld.S(nanobend.Val.signs.row(nanobend.VInj{k, x, a}, v, n, bits, f, o, h), nanobend.Val.signs.row(_, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c)
      Ld.S.eq(nanobend.Val.signs.row(nanobend.VInj{k, x, a}, v, n, bits, f, o, h), nanobend.Val.signs.row(exec.Val.load(nanobend.VInj{k, x, a}, at, c), exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c, Calm.srow(v, n, bits, f, o, h, at), Ld.srow2(v, n, bits, f, o, h, at, c, hr({==})))
    case nanobend.VRow{+m, +bs, +a}:
      %hc1 : Ld.S(nanobend.Val.signs.row(nanobend.VRow{m, bs, a}, v, n, bits, f, o, h), nanobend.Val.signs.row(_, exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c)
      Ld.S.eq(nanobend.Val.signs.row(nanobend.VRow{m, bs, a}, v, n, bits, f, o, h), nanobend.Val.signs.row(exec.Val.load(nanobend.VRow{m, bs, a}, at, c), exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c, Calm.srow(v, n, bits, f, o, h, at), Ld.srow2(v, n, bits, f, o, h, at, c, hr({==})))

def Ld.snum(+x: word.U64, +k: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val) ->
  {Ld.step(nanobend.Val.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP())), at, c)
    == nanobend.Val.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP())) : nanobend.Step}:
  %Ld.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h, at, c) : {Ld.step(nanobend.Val.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP())), at, c)
    == nanobend.Val.wrap(64n, k, 19n, _, nanobend.Val.low(bits, k), Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP())) : nanobend.Step}
  Ld.wrap(64n, k, 19n, nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h), nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP()), at, c)

def Ld.signs(v: nanobend.Val, n: Nat, +bits: U32, +f: nanobend.Frame, +o: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hh: Ld.hot(h)) ->
  Ld.S(nanobend.Val.signs(v, n, bits, f, o, h), nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, h), at, c):
  match v n:
    case nanobend.VNum{+x} 1n+m:
      +k = m
      +s = nanobend.Val.box(nanobend.Val.bit(bits, k), nanobend.VNum{x}, h)
      Ld.S.eq(nanobend.Val.wrap(64n, k, 19n, s, nanobend.Val.low(bits, k), f, Nat.add(o, nanobend.W_STEP())),
        nanobend.Val.wrap(64n, k, 19n, s, nanobend.Val.low(bits, k), Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP())), at, c, Calm.snum(x, k, bits, f, o, h, at), Ld.snum(x, k, bits, f, o, h, at, c))
    case nanobend.VNum{x} 0n:
      {==}
    case nanobend.VFar{+k, +t} +n:
      Bool.case(Nat.is_eq(at, k),
        b => Ld.SN(b, nanobend.Give{nanobend.VFar{k, t}, f, o, h}, Con{nanobend.WRow{n, bits}, Nil{}}, nanobend.Val.signs(Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t}), n, bits, Ld.frame(f, at, c), o, h), at, c),
        e => PP => kk => kk({==}, Equal.move(Bool, b => @g: Nat -> @ks: List<&2, nanobend.Wait> -> {nanobend.Term.run(g, nanobend.Val.signs(c, n, bits, Ld.frame(f, at, c), o, h), Ld.waits(ks, at, c)) == nanobend.Term.run(1n+g, nanobend.Give{nanobend.Val.fill(Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t}), c), Ld.frame(f, at, c), o, h}, Con{nanobend.WRow{n, bits}, Ld.waits(ks, at, c)}) : nanobend.Ran}, True{}, Nat.is_eq(at, k), e, Ld.sig.far(n, bits, Ld.frame(f, at, c), o, h, at, c, hc, hh))),
        e => Unit{})
    case nanobend.VOne{} +n:
      Ld.srow(nanobend.VOne{}, nanobend.VOne{}, nanobend.VOne{}, n, bits, f, o, h, at, c, {==}, e => {==}, Unit{}, {==}, hc, hh)
    case nanobend.VTup{+k, +a, +b} +n:
      +v = {nanobend.VTup{k, a, b} : nanobend.Val}
      Ld.srow(nanobend.Val.core(v), nanobend.Val.core(exec.Val.load(v, at, c)), v, n, bits, f, o, h, at, c, Ld.core(v, at, c), e => Ld.rowgo(1n+nanobend.CHAIN(), v, 0n, at, c, e), Ld.fillv(v, at, c, hc), {==}, hc, hh)
    case nanobend.VInj{+k, +x, +a} +n:
      +v = {nanobend.VInj{k, x, a} : nanobend.Val}
      Ld.srow(nanobend.Val.core(v), nanobend.Val.core(exec.Val.load(v, at, c)), v, n, bits, f, o, h, at, c, Ld.core(v, at, c), e => Ld.rowgo(1n+nanobend.CHAIN(), v, 0n, at, c, e), Ld.fillv(v, at, c, hc), {==}, hc, hh)
    case nanobend.VRow{+m, +bs, +a} +n:
      +v = {nanobend.VRow{m, bs, a} : nanobend.Val}
      Ld.srow(nanobend.Val.core(v), nanobend.Val.core(exec.Val.load(v, at, c)), v, n, bits, f, o, h, at, c, Ld.core(v, at, c), e => Ld.rowgo(1n+nanobend.CHAIN(), v, 0n, at, c, e), Ld.fillv(v, at, c, hc), {==}, hc, hh)

# A body's start: the same erasures.
def Ld.drop_end(t: nanobend.Took, +info: nanobend.Info, +size: U32, +todo: nanobend.Val, +vs: List<&2, nanobend.Val>, +o: Nat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.dropped(nanobend.Body.drop.end(t, info, size, todo, vs, o), at, c) == nanobend.Body.drop.end(Ld.took(t, at, c), info, size, Ld.todo(todo, at, c), Ld.vals(vs, at, c), o) : nanobend.Dropped}:
  match t:
    case nanobend.Took{nanobend.Slot{+val, mark}, +vars}:
      +lv = exec.Val.load(val, at, c)
      +lf = {nanobend.Frame{info, Ld.slots(vars, at, c), size, Ld.todo(todo, at, c)} : nanobend.Frame}
      +cv = nanobend.Val.cells(val)
      +o2 = Nat.add(o, nanobend.W_ERA())
      %Ld.cells(val, at, c, hc) : {Ld.dropped(nanobend.Dropped{nanobend.Frame{info, vars, size, todo}, Bool.pick(List<&2, nanobend.Val>, cv, Con{val, vs}, vs), Bool.pick(Nat, cv, o2, o)}, at, c)
        == nanobend.Dropped{lf, Bool.pick(List<&2, nanobend.Val>, _, Con{lv, Ld.vals(vs, at, c)}, Ld.vals(vs, at, c)), Bool.pick(Nat, _, o2, o)} : nanobend.Dropped}
      Bool.case(cv, b => {Ld.dropped(nanobend.Dropped{nanobend.Frame{info, vars, size, todo}, Bool.pick(List<&2, nanobend.Val>, b, Con{val, vs}, vs), Bool.pick(Nat, b, o2, o)}, at, c)
        == nanobend.Dropped{lf, Bool.pick(List<&2, nanobend.Val>, b, Con{lv, Ld.vals(vs, at, c)}, Ld.vals(vs, at, c)), Bool.pick(Nat, b, o2, o)} : nanobend.Dropped}, e => {==}, e => {==})

def Ld.drop(+i: U32, r: nanobend.Dropped, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.dropped(nanobend.Body.drop(i, r), at, c) == nanobend.Body.drop(i, Ld.dropped(r, at, c)) : nanobend.Dropped}:
  match r:
    case nanobend.Dropped{nanobend.Frame{+info, +vars, +size, +todo}, +vs, +o}:
      +k = U32.to_nat(i)
      %Ld.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), False{}, at, c) :
        {Ld.dropped(nanobend.Body.drop.end(nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), False{}), info, size, todo, vs, o), at, c)
          == nanobend.Body.drop.end(_, info, size, Ld.todo(todo, at, c), Ld.vals(vs, at, c), o) : nanobend.Dropped}
      Ld.drop_end(nanobend.Slots.take(nanobend.TRIE_BITS(), vars, k, nanobend.Trie.odd(k), False{}), info, size, todo, vs, o, at, c, hc)

def Ld.body(+gas: Nat, drop: List<&2, U32>, +r: nanobend.Dropped, +a: nanobend.Term, +d: Nat, +h: nanobend.Heat, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {Ld.step(nanobend.Body.erase(gas, drop, r, a, d, h), at, c) == nanobend.Body.erase(gas, drop, Ld.dropped(r, at, c), a, d, h) : nanobend.Step}:
  match drop r:
    case Nil{} nanobend.Dropped{+f, +vs, +o}:
      %Ld.herase(gas, h, vs, at, c, hc) : {nanobend.Walk{a, Ld.frame(f, at, c), d, o, nanobend.Heat.erase(gas, h, vs)} == nanobend.Walk{a, Ld.frame(f, at, c), d, o, _} : nanobend.Step}
      {==}
    case Con{+i, rest} r:
      %Ld.drop(i, r, at, c, hc) : {Ld.step(nanobend.Body.erase(gas, rest, nanobend.Body.drop(i, r), a, d, h), at, c) == nanobend.Body.erase(gas, rest, _, a, d, h) : nanobend.Step}
      Ld.body(gas, rest, nanobend.Body.drop(i, r), a, d, h, at, c, hc)

def Ld.oper(o: nanobend.Oper, +x: word.U64, +y: word.U64, +at: Nat, +c: nanobend.Val) ->
  {exec.Val.load(nanobend.Oper.apply(o, x, y), at, c) == nanobend.Oper.apply(o, x, y) : nanobend.Val}:
  match o:
    case nanobend.OAdd{}:
      {==}
    case nanobend.OSub{}:
      {==}
    case nanobend.OMlh{}:
      {==}
    case nanobend.OMul{}:
      {==}
    case nanobend.ODiv{}:
      {==}
    case nanobend.OMod{}:
      {==}
    case nanobend.OAnd{}:
      {==}
    case nanobend.OIor{}:
      {==}
    case nanobend.OXor{}:
      {==}
    case nanobend.OShl{}:
      {==}
    case nanobend.OShr{}:
      {==}
    case nanobend.OEql{}:
      {==}
    case nanobend.OLth{}:
      {==}

def Ld.back(last: Bool, +f: nanobend.Frame, +ks: List<&2, nanobend.Wait>, +at: Nat, +c: nanobend.Val) ->
  {Ld.waits(nanobend.Wait.back(last, f, ks), at, c) == nanobend.Wait.back(last, Ld.frame(f, at, c), Ld.waits(ks, at, c)) : List<&2, nanobend.Wait>}:
  match last:
    case True{}:
      {==}
    case False{}:
      {==}

def Ld.sigw(b: Bool, +k: Nat, +bits: U32, +at: Nat, +c: nanobend.Val) ->
  {Ld.wait(Bool.pick(nanobend.Wait, b, nanobend.WWrap{k, bits}, nanobend.WRow{k, bits}), at, c) == Bool.pick(nanobend.Wait, b, nanobend.WWrap{k, bits}, nanobend.WRow{k, bits}) : nanobend.Wait}:
  match b:
    case True{}:
      {==}
    case False{}:
      {==}

# How a run ended, against the run with the cell read in: the same failure;
# the same value, the cell read in, and heat; tired at the same step (any, if
# it was to stop for a far cell); or the first stopped for a far cell.
def Ld.tired(r: nanobend.Ran) -> Bool:
  match r:
    case nanobend.Tired{s, ks}:
      True{}
    case nanobend.End{why}:
      False{}
    case nanobend.Has{v, h}:
      False{}
    case nanobend.Miss{k, t, s, ks, mg, mf}:
      False{}

# Tired at a step that waits for the cell read in: the run with it read in
# goes on, in its next rounds, as the first's rest from that step would.
def Ld.TN(b: Bool, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +ks: List<&2, nanobend.Wait>, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match b:
    case True{}:
      @P: Type -> ({Step.wants(q, at) == False{} : Bool} -> (@p: Nat ->
        {nanobend.Fun.run(1n+p, r2) == nanobend.Fun.run(p, nanobend.Term.run(1n+nanobend.GAS(), nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(nanobend.Wait.onto(w, ks), at, c))) : nanobend.Ran}) -> P) -> P
    case False{}:
      Unit

def Ld.T(s: nanobend.Step, +ks: List<&2, nanobend.Wait>, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match s:
    case nanobend.Need{+k, t, q, w}:
      @P: Type -> ({Ld.tired(r2) == True{} : Bool} -> Ld.TN(Nat.is_eq(at, k), q, w, ks, r2, at, c) -> P) -> P
    case nanobend.Walk{t, f, d, o, h}:
      {nanobend.Tired{Ld.step(nanobend.Walk{t, f, d, o, h}, at, c), Ld.waits(ks, at, c)} == r2 : nanobend.Ran}
    case nanobend.Eval{t, n, f, d, o, h}:
      {nanobend.Tired{Ld.step(nanobend.Eval{t, n, f, d, o, h}, at, c), Ld.waits(ks, at, c)} == r2 : nanobend.Ran}
    case nanobend.Give{v, f, o, h}:
      {nanobend.Tired{Ld.step(nanobend.Give{v, f, o, h}, at, c), Ld.waits(ks, at, c)} == r2 : nanobend.Ran}

# A run that stopped for a far cell k (at the step q, its stack ks, its gas
# mg and rounds mf), against the run with the cell `at` read in: if k is that
# cell, the second is the first's rest from where it stopped, q with the cell
# in place (as Fun.resume runs it); Ld.R, of one round (no rounds: mf is 0n);
# Ld.R2, of a run's rounds.
def Ld.RM(b: Bool, +q: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match b:
    case True{}:
      @P: Type -> ({Step.wants(q, at) == False{} : Bool} -> {mf == 0n : Nat} -> {r2 == nanobend.Term.run(mg, nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(ks, at, c)) : nanobend.Ran} -> P) -> P
    case False{}:
      Unit

def Ld.RM2(b: Bool, +q: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match b:
    case True{}:
      @P: Type -> ({Step.wants(q, at) == False{} : Bool} -> {r2 == nanobend.Fun.run(mf, nanobend.Term.run(mg, nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(ks, at, c))) : nanobend.Ran} -> P) -> P
    case False{}:
      Unit

def Ld.R(r1: nanobend.Ran, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match r1:
    case nanobend.End{why}:
      {nanobend.End{why} == r2 : nanobend.Ran}
    case nanobend.Has{v, h}:
      {nanobend.Has{exec.Val.load(v, at, c), h} == r2 : nanobend.Ran}
    case nanobend.Tired{s, ks}:
      Ld.T(s, ks, r2, at, c)
    case nanobend.Miss{+k, t, q, ks, mg, mf}:
      Ld.RM(Nat.is_eq(at, k), q, ks, mg, mf, r2, at, c)

def Ld.R2(r1: nanobend.Ran, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val) -> Type:
  match r1:
    case nanobend.End{why}:
      {nanobend.End{why} == r2 : nanobend.Ran}
    case nanobend.Has{v, h}:
      {nanobend.Has{exec.Val.load(v, at, c), h} == r2 : nanobend.Ran}
    case nanobend.Tired{s, ks}:
      Ld.T(s, ks, r2, at, c)
    case nanobend.Miss{+k, t, q, ks, mg, mf}:
      Ld.RM2(Nat.is_eq(at, k), q, ks, mg, mf, r2, at, c)

# The run with the cell read in, tired after the step that the first must
# run again, and the first's stop: the rest of each as Ld.TN and Ld.RM say.
def Ld.zt(b: Bool, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +ks: List<&2, nanobend.Wait>, +s2: nanobend.Step, +at: Nat, +c: nanobend.Val, hs: Ld.SN(b, q, w, s2, at, c)) ->
  Ld.TN(b, q, w, ks, nanobend.Tired{s2, Ld.waits(ks, at, c)}, at, c):
  match b:
    case True{}:
      PP => kk => hs(PP, hq => hres => kk(hq, p => Equal.move(nanobend.Ran, y => {nanobend.Fun.run(p, nanobend.Term.run(nanobend.GAS(), s2, Ld.waits(ks, at, c))) == nanobend.Fun.run(p, y) : nanobend.Ran},
        nanobend.Term.run(nanobend.GAS(), s2, Ld.waits(ks, at, c)), nanobend.Term.run(1n+nanobend.GAS(), nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(nanobend.Wait.onto(w, ks), at, c)), hres(nanobend.GAS(), ks), {==})))
    case False{}:
      Unit{}

def Ld.rn(b: Bool, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +ks: List<&2, nanobend.Wait>, +s2: nanobend.Step, +g: Nat, +at: Nat, +c: nanobend.Val, hs: Ld.SN(b, q, w, s2, at, c)) ->
  Ld.RM(b, q, nanobend.Wait.onto(w, ks), 1n+1n+g, 0n, nanobend.Term.run(1n+g, s2, Ld.waits(ks, at, c)), at, c):
  match b:
    case True{}:
      PP => kk => hs(PP, hq => hres => kk(hq, {==}, hres(1n+g, ks)))
    case False{}:
      Unit{}

# A run with no steps left: both tired, where they are.
def Ld.zero_run(s1: nanobend.Step, +ks: List<&2, nanobend.Wait>, +s2: nanobend.Step, +at: Nat, +c: nanobend.Val, hs: Ld.S(s1, s2, at, c)) ->
  Ld.R(nanobend.Term.run(0n, s1, ks), nanobend.Term.run(0n, s2, Ld.waits(ks, at, c)), at, c):
  match s1:
    case nanobend.Need{+k, +t, +q, +w}:
      +lks = Ld.waits(ks, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, s2, lks), nanobend.Tired{s2, lks}, Run.zero(s2, lks)) : Ld.R(nanobend.Term.run(0n, nanobend.Need{k, t, q, w}, ks), _, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, nanobend.Need{k, t, q, w}, ks), nanobend.Tired{nanobend.Need{k, t, q, w}, ks}, Run.zero(nanobend.Need{k, t, q, w}, ks)) : Ld.R(_, nanobend.Tired{s2, lks}, at, c)
      P => kk => kk({==}, Ld.zt(Nat.is_eq(at, k), q, w, ks, s2, at, c, hs))
    case nanobend.Walk{+t, +f, +d, +o, +h}:
      +lks = Ld.waits(ks, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, s2, lks), nanobend.Tired{s2, lks}, Run.zero(s2, lks)) : Ld.R(nanobend.Term.run(0n, nanobend.Walk{t, f, d, o, h}, ks), _, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, nanobend.Walk{t, f, d, o, h}, ks), nanobend.Tired{nanobend.Walk{t, f, d, o, h}, ks}, Run.zero(nanobend.Walk{t, f, d, o, h}, ks)) : Ld.R(_, nanobend.Tired{s2, lks}, at, c)
      %hs : Ld.R(nanobend.Tired{nanobend.Walk{t, f, d, o, h}, ks}, nanobend.Tired{_, lks}, at, c)
      {==}
    case nanobend.Eval{+t, +n, +f, +d, +o, +h}:
      +lks = Ld.waits(ks, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, s2, lks), nanobend.Tired{s2, lks}, Run.zero(s2, lks)) : Ld.R(nanobend.Term.run(0n, nanobend.Eval{t, n, f, d, o, h}, ks), _, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, nanobend.Eval{t, n, f, d, o, h}, ks), nanobend.Tired{nanobend.Eval{t, n, f, d, o, h}, ks}, Run.zero(nanobend.Eval{t, n, f, d, o, h}, ks)) : Ld.R(_, nanobend.Tired{s2, lks}, at, c)
      %hs : Ld.R(nanobend.Tired{nanobend.Eval{t, n, f, d, o, h}, ks}, nanobend.Tired{_, lks}, at, c)
      {==}
    case nanobend.Give{+v, +f, +o, +h}:
      +lks = Ld.waits(ks, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, s2, lks), nanobend.Tired{s2, lks}, Run.zero(s2, lks)) : Ld.R(nanobend.Term.run(0n, nanobend.Give{v, f, o, h}, ks), _, at, c)
      %Equal.flip(nanobend.Ran, nanobend.Term.run(0n, nanobend.Give{v, f, o, h}, ks), nanobend.Tired{nanobend.Give{v, f, o, h}, ks}, Run.zero(nanobend.Give{v, f, o, h}, ks)) : Ld.R(_, nanobend.Tired{s2, lks}, at, c)
      %hs : Ld.R(nanobend.Tired{nanobend.Give{v, f, o, h}, ks}, nanobend.Tired{_, lks}, at, c)
      {==}

# The run with a far value and the run with its cell read in, step by step:
# each step's helper keeps them so (the lemmas above), until the first must
# look into a far cell.
def Ld.run(gas: Nat, s1: nanobend.Step, ks: List<&2, nanobend.Wait>, +s2: nanobend.Step, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hs: Ld.S(s1, s2, at, c)) ->
  Ld.R(nanobend.Term.run(gas, s1, ks), nanobend.Term.run(gas, s2, Ld.waits(ks, at, c)), at, c):
  match gas s1 ks:
    case 0n s1 ks:
      Ld.zero_run(s1, ks, s2, at, c, hs)
    case 1n+g nanobend.Need{+k, +t, +q, +w} +ks:
      Ld.rn(Nat.is_eq(at, k), q, w, ks, s2, g, at, c, hs)
    case 1n+g nanobend.Walk{+t, +f, +d, +o, nanobend.Cold{+why}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{t, f, d, o, nanobend.Cold{why}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      {==}
    case 1n+g nanobend.Eval{+t, +n, +f, +d, +o, nanobend.Cold{+why}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{t, n, f, d, o, nanobend.Cold{why}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Nil{}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Nil{}), nanobend.Term.run(1n+q, _, Ld.waits(Nil{}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WOpr{+w1, +w2, +w3}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WOpr{w1, w2, w3}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WOpr{w1, w2, w3}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WOpr2{+w1, +w2}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WOpr2{w1, w2}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WOpr2{w1, w2}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WTup{+w1, +w2}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WTup{w1, w2}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WTup{w1, w2}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WTup2{+w1}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WTup2{w1}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WTup2{w1}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WHand{+w1, +w2, +w3}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WHand{w1, w2, w3}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WHand{w1, w2, w3}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WHand2{+w1}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WHand2{w1}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WHand2{w1}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WRow{+w1, +w2}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WRow{w1, w2}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WRow{w1, w2}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WWrap{+w1, +w2}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WWrap{w1, w2}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WWrap{w1, w2}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WCall{+w1, +w2, +w3, +w4}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WCall{w1, w2, w3, w4}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WCall{w1, w2, w3, w4}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WRet{}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WRet{}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WRet{}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Cold{+why}} Con{nanobend.WBack{+w1}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Cold{why}}, Con{nanobend.WBack{w1}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WBack{w1}, rest}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Walk{nanobend.Lam{+p, +x, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Lam{p, x, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      %Ld.bind(f, b, at, c) : Ld.R(nanobend.Term.run(q, nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(q, nanobend.Walk{a, _, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Walk{a, nanobend.Frame.bind(f, b), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Walk{nanobend.Uni{+p, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Uni{p, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      %Ld.pop(f, at, c) : Ld.R(nanobend.Term.run(q, nanobend.Walk{a, nanobend.Frame.pop(f), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(q, nanobend.Walk{a, _, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Walk{a, nanobend.Frame.pop(f), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Walk{a, nanobend.Frame.pop(f), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Walk{nanobend.Get{+p, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Get{p, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Get.step(p, a, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), ks, nanobend.Get.step(p, a, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.get(p, a, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc, Unit{}))
    case 1n+g nanobend.Walk{nanobend.Mat{+p, +a, +b}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Mat{p, a, b}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Mat.step(p, a, b, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), ks, nanobend.Mat.step(p, a, b, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.mat(p, a, b, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc, Unit{}))
    case 1n+g nanobend.Walk{nanobend.Bod{+p, +drop, +a}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Bod{p, drop, a}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Body.erase(q, drop, nanobend.Dropped{f, Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), ks, nanobend.Body.erase(q, drop, nanobend.Dropped{Ld.frame(f, at, c), Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Body.erase(q, drop, nanobend.Dropped{f, Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Body.erase(q, drop, nanobend.Dropped{Ld.frame(f, at, c), Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.body(q, drop, nanobend.Dropped{f, Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.body(q, drop, nanobend.Dropped{f, Nil{}, o}, a, d, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Cal{+p, +x, +a, +b}, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Cal{p, x, a, b}, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WCall{True{}, Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(nanobend.Info.fun(info, x))), nanobend.Info.call(info, nanobend.Info.fun(info, x)), d}, ks}, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), Ld.frame(nanobend.Frame{info, vars, size, todo}, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), Ld.frame(nanobend.Frame{info, vars, size, todo}, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Var{+p1, +p2, +p3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Var{p1, p2, p3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Var{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Var{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Var{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Var{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Var{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Var{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.One{+p1}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.One{p1}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.One{p1}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.One{p1}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.One{p1}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.One{p1}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.One{p1}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.One{p1}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Inj{+p1, +p2, +p3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Inj{p1, p2, p3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Inj{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Inj{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Inj{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Inj{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Inj{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Inj{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Tup{+p1, +p2, +p3}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Tup{p1, p2, p3}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Tup{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Tup{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Tup{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Tup{p1, p2, p3}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Tup{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Tup{p1, p2, p3}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Num{+p1, +p2}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Num{p1, p2}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Num{p1, p2}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Num{p1, p2}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Num{p1, p2}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Num{p1, p2}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Num{p1, p2}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Num{p1, p2}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Opr{+p1, +p2, +p3, +p4}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Opr{p1, p2, p3, p4}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Opr{p1, p2, p3, p4}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Opr{p1, p2, p3, p4}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Opr{p1, p2, p3, p4}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Opr{p1, p2, p3, p4}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Opr{p1, p2, p3, p4}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Opr{p1, p2, p3, p4}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Sig{+p1, +p2, +p3, +p4, +p5}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Sig{p1, p2, p3, p4, p5}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Sig{p1, p2, p3, p4, p5}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Walk{nanobend.Non{}, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Walk{nanobend.Non{}, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(nanobend.Non{}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WRet{}, ks}, nanobend.Eval.step(nanobend.Non{}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(nanobend.Non{}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(nanobend.Non{}, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(nanobend.Non{}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(nanobend.Non{}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Sig{+p, +k, +bits, +core, +inj}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Sig{p, k, bits, core, inj}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      %Ld.sigw(nanobend.Term.is_born(core), k, bits, at, c) : Ld.R(nanobend.Term.run(q, nanobend.Eval.step(core, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{Bool.pick(nanobend.Wait, nanobend.Term.is_born(core), nanobend.WWrap{k, bits}, nanobend.WRow{k, bits}), ks}), nanobend.Term.run(q, nanobend.Eval.step(core, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{_, Ld.waits(ks, at, c)}), at, c)
      Ld.run(q, nanobend.Eval.step(core, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{Bool.pick(nanobend.Wait, nanobend.Term.is_born(core), nanobend.WWrap{k, bits}, nanobend.WRow{k, bits}), ks}, nanobend.Eval.step(core, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(core, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(core, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(core, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(core, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Tup{+p, +a, +b}, 0n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Tup{p, a, b}, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WTup{b, d}, ks}, nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Tup{+p, +a, +b}, 1n+r, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Tup{p, a, b}, 1n+r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WHand{b, r, d}, ks}, nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(a, 0n, f, d, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Opr{+p, +x, +a, +b}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Opr{p, x, a, b}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WOpr{x, b, d}, ks}, nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(a, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(a, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Cal{+p, +x, +a, +b}, +n, nanobend.Frame{+info, +vars, +size, +todo}, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Cal{p, x, a, b}, n, nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WCall{False{}, Bool.pick(nanobend.Term, nanobend.Term.is_non(a), b, nanobend.Fun.tree(nanobend.Info.fun(info, x))), nanobend.Info.call(info, nanobend.Info.fun(info, x)), Nat.add(d, nanobend.Info.weight(info))}, ks}, nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), Ld.frame(nanobend.Frame{info, vars, size, todo}, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), Ld.frame(nanobend.Frame{info, vars, size, todo}, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(a, nanobend.Term.hands(nanobend.Fun.head(nanobend.Info.fun(info, x)), a), nanobend.Frame{info, vars, size, todo}, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Eval{nanobend.Non{}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Non{}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Var{+p1, +p2, +p3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Var{p1, p2, p3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.One{+p1}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.One{p1}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Inj{+p1, +p2, +p3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Inj{p1, p2, p3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Num{+p1, +p2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Num{p1, p2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Lam{+p1, +p2, +p3, +p4}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Lam{p1, p2, p3, p4}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Uni{+p1, +p2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Uni{p1, p2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Get{+p1, +p2}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Get{p1, p2}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Mat{+p1, +p2, +p3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Mat{p1, p2, p3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Eval{nanobend.Bod{+p1, +p2, +p3}, +n, +f, +d, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} +ks:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Eval{nanobend.Bod{p1, p2, p3}, n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks), nanobend.Term.run(1n+q, _, Ld.waits(ks, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, ks, Ld.step(nanobend.Give{nanobend.VOne{}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Nil{}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Nil{}), nanobend.Term.run(1n+q, _, Ld.waits(Nil{}, at, c)), at, c)
      {==}
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr{+x, +b, +d}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr{x, b, d}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WOpr{x, b, d}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WOpr2{x, v}, rest}, nanobend.Eval.step(b, 0n, Ld.frame(f, at, c), d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(b, 0n, Ld.frame(f, at, c), d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(b, 0n, f, d, Nat.add(o, nanobend.Oper.work(x)), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WOpr2{+x, +a}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WOpr2{x, a}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WOpr2{x, a}, rest}, at, c)), at, c)
      %Ld.numb(a, at, c, hc) : Ld.R(nanobend.Term.run(q, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest), nanobend.Term.run(q, nanobend.Give{nanobend.Oper.apply(x, _, nanobend.Val.numb(exec.Val.load(v, at, c))), Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(rest, at, c)), at, c)
      %Ld.numb(v, at, c, hc) : Ld.R(nanobend.Term.run(q, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest), nanobend.Term.run(q, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), _), Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(rest, at, c)), at, c)
      %Ld.oper(x, nanobend.Val.numb(a), nanobend.Val.numb(v), at, c) : Ld.R(nanobend.Term.run(q, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest), nanobend.Term.run(q, nanobend.Give{_, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Ld.waits(rest, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest, Ld.step(nanobend.Give{nanobend.Oper.apply(x, nanobend.Val.numb(a), nanobend.Val.numb(v)), f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup{+b, +d}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup{b, d}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WTup{b, d}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(b, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WTup2{v}, rest}, nanobend.Eval.step(b, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(b, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(b, 0n, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(b, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(b, 0n, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WTup2{+a}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WTup2{a}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WTup2{a}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Val.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), rest, nanobend.Val.tup(exec.Val.load(a, at, c), exec.Val.load(v, at, c), Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Val.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Val.tup(exec.Val.load(a, at, c), exec.Val.load(v, at, c), Ld.frame(f, at, c), Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.tup(a, v, f, Nat.add(o, nanobend.W_STEP()), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand{+b, +r, +d}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand{b, r, d}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WHand{b, r, d}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Eval.step(b, r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), Con{nanobend.WHand2{v}, rest}, nanobend.Eval.step(b, r, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.S.eq(nanobend.Eval.step(b, r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), nanobend.Eval.step(b, r, Ld.frame(f, at, c), d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, Calm.eval(b, r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at), Ld.eval(b, r, f, d, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WHand2{+a}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WHand2{a}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WHand2{a}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Give{nanobend.VTup{nanobend.CBare{}, a, v}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest, Ld.step(nanobend.Give{nanobend.VTup{nanobend.CBare{}, a, v}, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRow{+n, +bits}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRow{n, bits}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WRow{n, bits}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Val.signs(v, n, bits, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), rest, nanobend.Val.signs(exec.Val.load(v, at, c), n, bits, Ld.frame(f, at, c), o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}), at, c, hc, Ld.signs(v, n, bits, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, at, c, hc, Unit{}))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WWrap{+n, +bits}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WWrap{n, bits}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WWrap{n, bits}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, f, o), rest, nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{exec.Val.load(v, at, c), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, Ld.frame(f, at, c), o), at, c, hc, Ld.S.eq(nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, f, o), nanobend.Val.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{exec.Val.load(v, at, c), nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, Ld.frame(f, at, c), o), at, c, Calm.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, f, o, at), Ld.wrap(64n, n, nanobend.CHAIN(), nanobend.Signed{v, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, bits, f, o, at, c)))
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WCall{+last, +t, +info, +d}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WCall{last, t, info, d}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WCall{last, t, info, d}, rest}, at, c)), at, c)
      %Ld.back(last, f, rest, at, c) : Ld.R(nanobend.Term.run(q, nanobend.Walk{t, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})}, d, 0n, nanobend.Heat.call(last, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o, d)}, nanobend.Wait.back(last, f, rest)), nanobend.Term.run(q, Ld.step(nanobend.Walk{t, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})}, d, 0n, nanobend.Heat.call(last, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o, d)}, at, c), _), at, c)
      Ld.run(q, nanobend.Walk{t, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})}, d, 0n, nanobend.Heat.call(last, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o, d)}, nanobend.Wait.back(last, f, rest), Ld.step(nanobend.Walk{t, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(v, nanobend.VOne{})}, d, 0n, nanobend.Heat.call(last, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o, d)}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WRet{}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WRet{}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WRet{}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Give{v, f, 0n, nanobend.Heat.pay(nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o)}, rest, Ld.step(nanobend.Give{v, f, 0n, nanobend.Heat.pay(nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}, o)}, at, c), at, c, hc, {==})
    case 1n+g nanobend.Give{+v, +f, +o, nanobend.Heat{+h1, +h2, +h3, +h4, +h5, +h6, +h7}} Con{nanobend.WBack{+caller}, +rest}:
      +q = g
      %hs : Ld.R(nanobend.Term.run(1n+q, nanobend.Give{v, f, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, Con{nanobend.WBack{caller}, rest}), nanobend.Term.run(1n+q, _, Ld.waits(Con{nanobend.WBack{caller}, rest}, at, c)), at, c)
      Ld.run(q, nanobend.Give{v, caller, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, rest, Ld.step(nanobend.Give{v, caller, o, nanobend.Heat{h1, h2, h3, h4, h5, h6, h7}}, at, c), at, c, hc, {==})

# One round's relation is its rounds' with none left (Fun.run(0n, x) is x;
# a stop's rounds are none).
def Ld.rm0(b: Bool, +q: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, h: Ld.RM(b, q, ks, mg, mf, r2, at, c)) ->
  Ld.RM2(b, q, ks, mg, mf, r2, at, c):
  match b:
    case True{}:
      +y = nanobend.Term.run(mg, nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(ks, at, c))
      PP => kk => h(PP, hq => e0 => e1 =>
        kk(hq, Equal.move(Nat, m => {r2 == nanobend.Fun.run(m, y) : nanobend.Ran}, 0n, mf, Equal.flip(Nat, mf, 0n, e0), e1)))
    case False{}:
      Unit{}

def Ld.r2(r1: nanobend.Ran, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, hr: Ld.R(r1, r2, at, c)) -> Ld.R2(r1, r2, at, c):
  match r1:
    case nanobend.End{why}:
      hr
    case nanobend.Has{v, h}:
      hr
    case nanobend.Tired{s, ks}:
      hr
    case nanobend.Miss{+k, +t, +q, +ks, +mg, +mf}:
      Ld.rm0(Nat.is_eq(at, k), q, ks, mg, mf, r2, at, c, hr)

# A stop in a later round: the run with the cell read in goes on, in those
# rounds, as the first's rest from where it stopped.
def Ld.rmm(b: Bool, +q: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat, +p: Nat, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, h: Ld.RM(b, q, ks, mg, mf, r2, at, c)) ->
  Ld.RM2(b, q, ks, mg, 1n+p, nanobend.Fun.run(1n+p, r2), at, c):
  match b:
    case True{}:
      +y = nanobend.Term.run(mg, nanobend.Step.fill(Ld.step(q, at, c), c), Ld.waits(ks, at, c))
      PP => kk => h(PP, hq => e0 => e1 =>
        kk(hq, Equal.move(nanobend.Ran, z => {nanobend.Fun.run(1n+p, r2) == nanobend.Fun.run(1n+p, z) : nanobend.Ran}, r2, y, e1, {==})))
    case False{}:
      Unit{}

def Ld.tm(b: Bool, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +ks: List<&2, nanobend.Wait>, +p: Nat, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, h: Ld.TN(b, q, w, ks, r2, at, c)) ->
  Ld.RM2(b, q, nanobend.Wait.onto(w, ks), 1n+nanobend.GAS(), p, nanobend.Fun.run(1n+p, r2), at, c):
  match b:
    case True{}:
      PP => kk => h(PP, hq => hres => kk(hq, hres(p)))
    case False{}:
      Unit{}

def Ld.rmiss(p: Nat, +k: Nat, +t: U32, +q: nanobend.Step, +w: List<&2, nanobend.Wait>, +ks: List<&2, nanobend.Wait>, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, h: Ld.TN(Nat.is_eq(at, k), q, w, ks, r2, at, c)) ->
  Ld.R2(nanobend.Fun.run(p, nanobend.Miss{k, t, q, nanobend.Wait.onto(w, ks), 1n+nanobend.GAS(), 0n}), nanobend.Fun.run(1n+p, r2), at, c):
  match p:
    case 0n:
      Ld.tm(Nat.is_eq(at, k), q, w, ks, 0n, r2, at, c, h)
    case 1n+g:
      Ld.tm(Nat.is_eq(at, k), q, w, ks, 1n+g, r2, at, c, h)

# A run's rounds: each round as Ld.run.
def Ld.rounds(far: Nat, r1: nanobend.Ran, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hr: Ld.R(r1, r2, at, c)) ->
  Ld.R2(nanobend.Fun.run(far, r1), nanobend.Fun.run(far, r2), at, c):
  match far r1:
    case 0n r1:
      Ld.r2(r1, r2, at, c, hr)
    case 1n+p nanobend.End{+why}:
      %hr : Ld.R2(nanobend.End{why}, nanobend.Fun.run(1n+p, _), at, c)
      {==}
    case 1n+p nanobend.Has{+v, +h}:
      %hr : Ld.R2(nanobend.Has{v, h}, nanobend.Fun.run(1n+p, _), at, c)
      {==}
    case 1n+p nanobend.Miss{+k, +t, +q, +ks, +mg, +mf}:
      Ld.rmm(Nat.is_eq(at, k), q, ks, mg, mf, p, r2, at, c, hr)
    case 1n+p nanobend.Tired{nanobend.Need{+k, +t, +q, +w}, +ks}:
      +pp = p
      hr(Ld.R2(nanobend.Fun.run(1n+pp, nanobend.Tired{nanobend.Need{k, t, q, w}, ks}), nanobend.Fun.run(1n+pp, r2), at, c), e => tn => Ld.rmiss(pp, k, t, q, w, ks, r2, at, c, tn))
    case 1n+p nanobend.Tired{nanobend.Walk{+t, +f, +d, +o, +h}, +ks}:
      +s = {nanobend.Walk{t, f, d, o, h} : nanobend.Step}
      %hr : Ld.R2(nanobend.Fun.run(1n+p, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+p, _), at, c)
      Ld.rounds(p, nanobend.Term.run(nanobend.GAS(), s, ks), nanobend.Term.run(nanobend.GAS(), Ld.step(s, at, c), Ld.waits(ks, at, c)), at, c, hc,
        Ld.run(nanobend.GAS(), s, ks, Ld.step(s, at, c), at, c, hc, {==}))
    case 1n+p nanobend.Tired{nanobend.Eval{+t, +n, +f, +d, +o, +h}, +ks}:
      +s = {nanobend.Eval{t, n, f, d, o, h} : nanobend.Step}
      %hr : Ld.R2(nanobend.Fun.run(1n+p, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+p, _), at, c)
      Ld.rounds(p, nanobend.Term.run(nanobend.GAS(), s, ks), nanobend.Term.run(nanobend.GAS(), Ld.step(s, at, c), Ld.waits(ks, at, c)), at, c, hc,
        Ld.run(nanobend.GAS(), s, ks, Ld.step(s, at, c), at, c, hc, {==}))
    case 1n+p nanobend.Tired{nanobend.Give{+v, +f, +o, +h}, +ks}:
      +s = {nanobend.Give{v, f, o, h} : nanobend.Step}
      %hr : Ld.R2(nanobend.Fun.run(1n+p, nanobend.Tired{s, ks}), nanobend.Fun.run(1n+p, _), at, c)
      Ld.rounds(p, nanobend.Term.run(nanobend.GAS(), s, ks), nanobend.Term.run(nanobend.GAS(), Ld.step(s, at, c), Ld.waits(ks, at, c)), at, c, hc,
        Ld.run(nanobend.GAS(), s, ks, Ld.step(s, at, c), at, c, hc, {==}))

# A run tired with its cell read in ends out of work.
def Ld.tend(r2: nanobend.Ran, h: {Ld.tired(r2) == True{} : Bool}) ->
  {laws.Ran.view(nanobend.Fun.call.end(r2)) == laws.RFail{"out of work"} : laws.RanView}:
  match r2:
    case nanobend.Tired{s, ks}:
      {==}
    case nanobend.End{why}:
      Empty.absurd({laws.Ran.view(nanobend.Fun.call.end(nanobend.End{why})) == laws.RFail{"out of work"} : laws.RanView}, Bool.clash(h))
    case nanobend.Has{v, hh}:
      Empty.absurd({laws.Ran.view(nanobend.Fun.call.end(nanobend.Has{v, hh})) == laws.RFail{"out of work"} : laws.RanView}, Bool.clash(h))
    case nanobend.Miss{k, t, s, ks, mg, mf}:
      Empty.absurd({laws.Ran.view(nanobend.Fun.call.end(nanobend.Miss{k, t, s, ks, mg, mf})) == laws.RFail{"out of work"} : laws.RanView}, Bool.clash(h))

# How the two runs end, as a step sees them (laws.Ran.view).
def Ld.out(r1: nanobend.Ran, +r2: nanobend.Ran, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, hr: Ld.R2(r1, r2, at, c)) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(r1), nanobend.Fun.call.end(r2))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(r1), at, c)) : laws.RanView}:
  match r1:
    case nanobend.End{+why}:
      %hr : {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.End{why}), nanobend.Fun.call.end(_))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(nanobend.End{why}), at, c)) : laws.RanView}
      {==}
    case nanobend.Has{+v, +h}:
      %hr : {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.Has{v, h}), nanobend.Fun.call.end(_))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(nanobend.Has{v, h}), at, c)) : laws.RanView}
      %Ld.flat(v, at, c, hc) : {laws.RDone{_, h} == laws.RDone{exec.Val.load(nanobend.Val.flat(v), at, c), h} : laws.RanView}
      {==}
    case nanobend.Tired{nanobend.Need{+k, +t, +q, +w}, +ks}:
      hr({laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.Tired{nanobend.Need{k, t, q, w}, ks}), nanobend.Fun.call.end(r2))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(nanobend.Tired{nanobend.Need{k, t, q, w}, ks}), at, c)) : laws.RanView}, e => tn => Ld.tend(r2, e))
    case nanobend.Tired{nanobend.Walk{+t, +f, +d, +o, +h}, +ks}:
      %hr : {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.Tired{nanobend.Walk{t, f, d, o, h}, ks}), nanobend.Fun.call.end(_))) == laws.RFail{"out of work"} : laws.RanView}
      {==}
    case nanobend.Tired{nanobend.Eval{+t, +n, +f, +d, +o, +h}, +ks}:
      %hr : {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.Tired{nanobend.Eval{t, n, f, d, o, h}, ks}), nanobend.Fun.call.end(_))) == laws.RFail{"out of work"} : laws.RanView}
      {==}
    case nanobend.Tired{nanobend.Give{+v, +f, +o, +h}, +ks}:
      %hr : {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(nanobend.Tired{nanobend.Give{v, f, o, h}, ks}), nanobend.Fun.call.end(_))) == laws.RFail{"out of work"} : laws.RanView}
      {==}
    case nanobend.Miss{k, t, s, ks, mg, mf}:
      {==}

# engine_far: a run whose argument has a far cell `at`, and the run with that
# cell read in (c, a kept cell), end the same way, the value given with c in
# place and the same heat, unless the first stopped for a far cell.
def Ld.engine(+at: Nat, +c: nanobend.Val, f: nanobend.Fun, +a: nanobend.Val, +h: nanobend.Heat, +hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, exec.Val.load(a, at, c), h))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call(f, a, h), at, c)) : laws.RanView}:
  match f:
    case nanobend.Fun{+name, +ar, +rt, +tree, +form, +book, +entry}:
      +g = {nanobend.Fun{name, ar, rt, tree, form, book, entry} : nanobend.Fun}
      +info = {nanobend.Info{nanobend.Fun.name(g), nanobend.Fun.home(g, word.Tip{}), nanobend.Fun.size(g)} : nanobend.Info}
      +s = {nanobend.Walk{tree, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(a, nanobend.VOne{})}, 0n, 0n, nanobend.Heat.run(h)} : nanobend.Step}
      +r1 = nanobend.Term.run(nanobend.GAS(), s, Nil{})
      +r2 = nanobend.Term.run(nanobend.GAS(), Ld.step(s, at, c), Nil{})
      Ld.out(nanobend.Fun.run(nanobend.FAR(), r1), nanobend.Fun.run(nanobend.FAR(), r2), at, c, hc,
        Ld.rounds(nanobend.FAR(), r1, r2, at, c, hc, Ld.run(nanobend.GAS(), s, Nil{}, Ld.step(s, at, c), at, c, hc, {==})))

# engine_far (LAWS.bend), proved.
def engine_far.proof() -> laws.Laws.engine_far():
  at => c => f => a => h => hc => Ld.engine(at, c, f, a, h, hc)

# engine_resume, from the run's relation (Ld.R2's stop at the cell read in)
# ----------------------------------------------------------------------------

def Ld.unfail(r: Result<&2, &2, nanobend.Ran, nanobend.Run>) -> nanobend.Ran:
  match r:
    case Fail{x}:
      x
    case Done{x}:
      nanobend.End{""}

def Ld.isend.ran(x: nanobend.Ran) -> Bool:
  match x:
    case nanobend.Miss{a, b, c, d, e, f}:
      False{}
    case nanobend.End{w}:
      True{}
    case nanobend.Has{v, h}:
      True{}
    case nanobend.Tired{s, ks}:
      True{}

def Ld.isend(r: Result<&2, &2, nanobend.Ran, nanobend.Run>) -> Bool:
  match r:
    case Fail{x}:
      Ld.isend.ran(x)
    case Done{x}:
      True{}

# A run that Fun.call.end says stopped for a far cell: that stop.
def Ld.endmiss(x: nanobend.Ran, +at: Nat, +t: U32, +s: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat,
  e: {nanobend.Fun.call.end(x) == Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}) -> {x == nanobend.Miss{at, t, s, ks, mg, mf} : nanobend.Ran}:
  match x:
    case nanobend.Has{+v, +hh}:
      Empty.absurd({nanobend.Has{v, hh} == nanobend.Miss{at, t, s, ks, mg, mf} : nanobend.Ran}, Result.clash(&2, &2, nanobend.Ran, nanobend.Run, nanobend.Miss{at, t, s, ks, mg, mf}, nanobend.Run{nanobend.Val.flat(v), hh},
        Equal.flip(Result<&2, &2, nanobend.Ran, nanobend.Run>, Done{nanobend.Run{nanobend.Val.flat(v), hh}}, Fail{nanobend.Miss{at, t, s, ks, mg, mf}}, e)))
    case nanobend.Tired{+s1, +ks1}:
      Empty.absurd({nanobend.Tired{s1, ks1} == nanobend.Miss{at, t, s, ks, mg, mf} : nanobend.Ran}, Bool.clash(Equal.flip(Bool, True{}, False{},
        Equal.move(Result<&2, &2, nanobend.Ran, nanobend.Run>, z => {Ld.isend(Fail{nanobend.End{"out of work"}}) == Ld.isend(z) : Bool}, Fail{nanobend.End{"out of work"}}, Fail{nanobend.Miss{at, t, s, ks, mg, mf}}, e, {==}))))
    case nanobend.End{+why}:
      Empty.absurd({nanobend.End{why} == nanobend.Miss{at, t, s, ks, mg, mf} : nanobend.Ran}, Bool.clash(Equal.flip(Bool, True{}, False{},
        Equal.move(Result<&2, &2, nanobend.Ran, nanobend.Run>, z => {Ld.isend(Fail{nanobend.End{why}}) == Ld.isend(z) : Bool}, Fail{nanobend.End{why}}, Fail{nanobend.Miss{at, t, s, ks, mg, mf}}, e, {==}))))
    case nanobend.Miss{+x1, +x2, +x3, +x4, +x5, +x6}:
      Equal.move(Result<&2, &2, nanobend.Ran, nanobend.Run>, z => {Ld.unfail(Fail{nanobend.Miss{x1, x2, x3, x4, x5, x6}}) == Ld.unfail(z) : nanobend.Ran}, Fail{nanobend.Miss{x1, x2, x3, x4, x5, x6}}, Fail{nanobend.Miss{at, t, s, ks, mg, mf}}, e, {==})

def Ld.eqself(+at: Nat) -> {Nat.is_eq(at, at) == True{} : Bool}:
  Bool.case(Nat.is_eq(at, at), b => {b == True{} : Bool}, e => {==}, e => Empty.absurd({False{} == True{} : Bool}, Nat.eq.self(at, e)))

# Loading a value and putting the cell in its core commute, for a cell whose
# parts never name it.
def Ld.loadfill(x: nanobend.Val, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, +hcc: {exec.Val.load(c, at, c) == c : nanobend.Val}) ->
  {exec.Val.load(nanobend.Val.fill(x, c), at, c) == nanobend.Val.fill(exec.Val.load(x, at, c), c) : nanobend.Val}:
  match x:
    case nanobend.VInj{nanobend.CBare{}, +b, +a}:
      Equal.move(nanobend.Val, y => {nanobend.VInj{nanobend.CBare{}, b, exec.Val.load(nanobend.Val.fill(a, c), at, c)} == nanobend.VInj{nanobend.CBare{}, b, y} : nanobend.Val},
        exec.Val.load(nanobend.Val.fill(a, c), at, c), nanobend.Val.fill(exec.Val.load(a, at, c), c), Ld.loadfill(a, at, c, hc, hcc), {==})
    case nanobend.VRow{+n, +bits, +a}:
      Equal.move(nanobend.Val, y => {nanobend.VRow{n, bits, exec.Val.load(nanobend.Val.fill(a, c), at, c)} == nanobend.VRow{n, bits, y} : nanobend.Val},
        exec.Val.load(nanobend.Val.fill(a, c), at, c), nanobend.Val.fill(exec.Val.load(a, at, c), c), Ld.loadfill(a, at, c, hc, hcc), {==})
    case nanobend.VFar{+k, +t}:
      Bool.case(Nat.is_eq(at, k), b => {exec.Val.load(c, at, c) == nanobend.Val.fill(Bool.pick(nanobend.Val, b, c, nanobend.VFar{k, t}), c) : nanobend.Val},
        e => Equal.move(nanobend.Val, y => {exec.Val.load(c, at, c) == y : nanobend.Val}, c, nanobend.Val.fill(c, c), Equal.flip(nanobend.Val, nanobend.Val.fill(c, c), c, Ld.fillc(c, hc)), hcc),
        e => hcc)
    case nanobend.VInj{nanobend.CKept{k}, b, a}:
      hcc
    case nanobend.VInj{nanobend.CBorn{k}, b, a}:
      hcc
    case nanobend.VTup{k, a, b}:
      hcc
    case nanobend.VOne{}:
      hcc
    case nanobend.VNum{n}:
      hcc

def Ld.fillstep(s: nanobend.Step, +at: Nat, +c: nanobend.Val, +hc: {laws.Val.cell(c) == True{} : Bool}, +hcc: {exec.Val.load(c, at, c) == c : nanobend.Val}) ->
  {Ld.step(nanobend.Step.fill(s, c), at, c) == nanobend.Step.fill(Ld.step(s, at, c), c) : nanobend.Step}:
  match s:
    case nanobend.Walk{+t, nanobend.Frame{+info, +vars, +size, nanobend.VTup{+k, +x, +rest}}, +d, +o, +h}:
      Equal.move(nanobend.Val, y => {nanobend.Walk{t, nanobend.Frame{info, Ld.slots(vars, at, c), size, nanobend.VTup{k, exec.Val.load(nanobend.Val.fill(x, c), at, c), Ld.todo(rest, at, c)}}, d, o, h} == nanobend.Walk{t, nanobend.Frame{info, Ld.slots(vars, at, c), size, nanobend.VTup{k, y, Ld.todo(rest, at, c)}}, d, o, h} : nanobend.Step},
        exec.Val.load(nanobend.Val.fill(x, c), at, c), nanobend.Val.fill(exec.Val.load(x, at, c), c), Ld.loadfill(x, at, c, hc, hcc), {==})
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VNum{n}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, o, h}:
      {==}
    case nanobend.Eval{t, n, f, d, o, h}:
      {==}
    case nanobend.Give{+x, +f, +o, +h}:
      Equal.move(nanobend.Val, y => {nanobend.Give{exec.Val.load(nanobend.Val.fill(x, c), at, c), Ld.frame(f, at, c), o, h} == nanobend.Give{y, Ld.frame(f, at, c), o, h} : nanobend.Step},
        exec.Val.load(nanobend.Val.fill(x, c), at, c), nanobend.Val.fill(exec.Val.load(x, at, c), c), Ld.loadfill(x, at, c, hc, hcc), {==})
    case nanobend.Need{k, t, q, w}:
      {==}

def Ld.fillwants(s: nanobend.Step, +c: nanobend.Val, +at: Nat, hq: {Step.wants(s, at) == False{} : Bool}) -> {Step.wants(nanobend.Step.fill(s, c), at) == False{} : Bool}:
  match s:
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VTup{k, x, rest}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VOne{}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VNum{n}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VInj{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VRow{q1, q2, q3}}, d, o, h}:
      {==}
    case nanobend.Walk{t, nanobend.Frame{info, vars, size, nanobend.VFar{q1, q2}}, d, o, h}:
      {==}
    case nanobend.Eval{t, n, f, d, o, h}:
      {==}
    case nanobend.Give{x, f, o, h}:
      {==}
    case nanobend.Need{k, t, q, w}:
      hq

# The resumed run against the run with the cell read in from its start.
def Ld.resume(+at: Nat, +c: nanobend.Val, f: nanobend.Fun, +a: nanobend.Val, +h: nanobend.Heat,
  +t: U32, +s: nanobend.Step, +ks: List<&2, nanobend.Wait>, +mg: Nat, +mf: Nat,
  +hc: {laws.Val.cell(c) == True{} : Bool}, +hcc: {exec.Val.load(c, at, c) == c : nanobend.Val},
  hm: {nanobend.Fun.call(f, a, h) == Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, c), nanobend.Fun.call(f, exec.Val.load(a, at, c), h))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, c), at, c)) : laws.RanView}:
  match f:
    case nanobend.Fun{+name, +ar, +rt, +tree, +form, +book, +entry}:
      +g = {nanobend.Fun{name, ar, rt, tree, form, book, entry} : nanobend.Fun}
      +info = {nanobend.Info{nanobend.Fun.name(g), nanobend.Fun.home(g, word.Tip{}), nanobend.Fun.size(g)} : nanobend.Info}
      +s0 = {nanobend.Walk{tree, nanobend.Frame{info, nanobend.KNone{}, 0, nanobend.Val.pair(a, nanobend.VOne{})}, 0n, 0n, nanobend.Heat.run(h)} : nanobend.Step}
      +r1 = nanobend.Term.run(nanobend.GAS(), s0, Nil{})
      +r2 = nanobend.Term.run(nanobend.GAS(), Ld.step(s0, at, c), Nil{})
      +fs = nanobend.Step.fill(s, c)
      +ls = nanobend.Step.fill(Ld.step(s, at, c), c)
      +rr = nanobend.Fun.run(mf, nanobend.Term.run(mg, fs, ks))
      +lr = nanobend.Fun.run(mf, nanobend.Term.run(mg, ls, Ld.waits(ks, at, c)))
      hr2 = Ld.rounds(nanobend.FAR(), r1, r2, at, c, hc, Ld.run(nanobend.GAS(), s0, Nil{}, Ld.step(s0, at, c), at, c, hc, {==}))
      hx = Ld.endmiss(nanobend.Fun.run(nanobend.FAR(), r1), at, t, s, ks, mg, mf, hm)
      hm2 = Equal.move(Bool, b => Ld.RM2(b, s, ks, mg, mf, nanobend.Fun.run(nanobend.FAR(), r2), at, c), Nat.is_eq(at, at), True{}, Ld.eqself(at),
        Equal.move(nanobend.Ran, x => Ld.R2(x, nanobend.Fun.run(nanobend.FAR(), r2), at, c), nanobend.Fun.run(nanobend.FAR(), r1), nanobend.Miss{at, t, s, ks, mg, mf}, hx, hr2))
      hm2({laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(rr), nanobend.Fun.call.end(nanobend.Fun.run(nanobend.FAR(), r2)))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(rr), at, c)) : laws.RanView},
        hq => hl =>
          Equal.move(nanobend.Ran, y => {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call.end(rr), nanobend.Fun.call.end(y))) == laws.Ran.view(laws.Ran.load(nanobend.Fun.call.end(rr), at, c)) : laws.RanView},
            lr, nanobend.Fun.run(nanobend.FAR(), r2), Equal.flip(nanobend.Ran, nanobend.Fun.run(nanobend.FAR(), r2), lr, hl),
            Ld.out(rr, lr, at, c, hc,
              Ld.rounds(mf, nanobend.Term.run(mg, fs, ks), nanobend.Term.run(mg, ls, Ld.waits(ks, at, c)), at, c, hc,
                Ld.run(mg, fs, ks, ls, at, c, hc, Ld.S.eq(fs, ls, at, c, Ld.fillwants(s, c, at, hq), Ld.fillstep(s, at, c, hc, hcc)))))))

# engine_resume (LAWS.bend), proved.
def engine_resume.proof() -> laws.Laws.engine_resume():
  at => c => f => a => h => t => s => ks => mg => mf => hc => hcc => hm => Ld.resume(at, c, f, a, h, t, s, ks, mg, mf, hc, hcc, hm)

# The state on disk: far_done, from engine_far
# --------------------------------------------
#
# One cell read in (laws.Tree.load_all) commutes with every walk all in
# memory (Load.*), with every step of a body that ends (Comm: an Exec, or a
# failure in words; given the engine's part, engine_far), and with a Tx's
# start and end (TComm); a body's run never gives the Tx a stop for a cell
# that it would take as a failure (RunOk).

# x, the read r in what it gave (as laws.Ran.load, a value's read or none).
def Ran.loadr(x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +at: Nat, +r: exec.Read) -> Result<&2, &2, nanobend.Ran, nanobend.Run>:
  match x:
    case Done{nanobend.Run{gave, heat}}:
      Done{nanobend.Run{laws.Read.load(gave, at, r), heat}}
    case Fail{ran}:
      Fail{ran}

# The engine at one cell read in (r): a run on a value with r read in ends as
# the run on it did, unless that one stopped for a far cell.
def Eng.r(+at: Nat, +r: exec.Read) -> Type:
  @f: nanobend.Fun -> @a: nanobend.Val -> @h: nanobend.Heat ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, laws.Read.load(a, at, r), h))) == laws.Ran.view(Ran.loadr(nanobend.Fun.call(f, a, h), at, r)) : laws.RanView}

# A value's read in a value is the cell read in (exec.Val.load).
def Read.load_val(v: nanobend.Val, +at: Nat, +c: nanobend.Val) -> {exec.Val.load(v, at, c) == laws.Read.load(v, at, exec.ReadVal{c}) : nanobend.Val}:
  match v:
    case nanobend.VFar{b, t}:
      {==}
    case nanobend.VTup{+k, +a, +b}:
      Equal.trans(nanobend.Val, nanobend.VTup{k, exec.Val.load(a, at, c), exec.Val.load(b, at, c)}, nanobend.VTup{k, laws.Read.load(a, at, exec.ReadVal{c}), exec.Val.load(b, at, c)}, nanobend.VTup{k, laws.Read.load(a, at, exec.ReadVal{c}), laws.Read.load(b, at, exec.ReadVal{c})},
        Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VTup{k, w, exec.Val.load(b, at, c)}, exec.Val.load(a, at, c), laws.Read.load(a, at, exec.ReadVal{c}), Read.load_val(a, at, c)),
        Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VTup{k, laws.Read.load(a, at, exec.ReadVal{c}), w}, exec.Val.load(b, at, c), laws.Read.load(b, at, exec.ReadVal{c}), Read.load_val(b, at, c)))
    case nanobend.VInj{+k, +x, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VInj{k, x, w}, exec.Val.load(a, at, c), laws.Read.load(a, at, exec.ReadVal{c}), Read.load_val(a, at, c))
    case nanobend.VRow{+n, +bits, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VRow{n, bits, w}, exec.Val.load(a, at, c), laws.Read.load(a, at, exec.ReadVal{c}), Read.load_val(a, at, c))
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{x}:
      {==}

# A map's read leaves a value as it is.
def Read.load_map(v: nanobend.Val, +at: Nat, +t: state.Tree) -> {v == laws.Read.load(v, at, exec.ReadMap{t}) : nanobend.Val}:
  match v:
    case nanobend.VFar{b, u}:
      {==}
    case nanobend.VTup{+k, +a, +b}:
      Equal.trans(nanobend.Val, nanobend.VTup{k, a, b}, nanobend.VTup{k, laws.Read.load(a, at, exec.ReadMap{t}), b}, nanobend.VTup{k, laws.Read.load(a, at, exec.ReadMap{t}), laws.Read.load(b, at, exec.ReadMap{t})},
        Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VTup{k, w, b}, a, laws.Read.load(a, at, exec.ReadMap{t}), Read.load_map(a, at, t)),
        Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VTup{k, laws.Read.load(a, at, exec.ReadMap{t}), w}, b, laws.Read.load(b, at, exec.ReadMap{t}), Read.load_map(b, at, t)))
    case nanobend.VInj{+k, +x, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VInj{k, x, w}, a, laws.Read.load(a, at, exec.ReadMap{t}), Read.load_map(a, at, t))
    case nanobend.VRow{+n, +bits, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, w => nanobend.VRow{n, bits, w}, a, laws.Read.load(a, at, exec.ReadMap{t}), Read.load_map(a, at, t))
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{x}:
      {==}

def Ran.loadr_val(x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +at: Nat, +c: nanobend.Val) -> {laws.Ran.load(x, at, c) == Ran.loadr(x, at, exec.ReadVal{c}) : Result<&2, &2, nanobend.Ran, nanobend.Run>}:
  match x:
    case Done{nanobend.Run{+gave, +heat}}:
      Equal.cong(nanobend.Val, Result<&2, &2, nanobend.Ran, nanobend.Run>, w => Done{nanobend.Run{w, heat}}, exec.Val.load(gave, at, c), laws.Read.load(gave, at, exec.ReadVal{c}), Read.load_val(gave, at, c))
    case Fail{ran}:
      {==}

def Ran.loadr_map(x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +at: Nat, +t: state.Tree) -> {x == Ran.loadr(x, at, exec.ReadMap{t}) : Result<&2, &2, nanobend.Ran, nanobend.Run>}:
  match x:
    case Done{nanobend.Run{+gave, +heat}}:
      Equal.cong(nanobend.Val, Result<&2, &2, nanobend.Ran, nanobend.Run>, w => Done{nanobend.Run{w, heat}}, gave, laws.Read.load(gave, at, exec.ReadMap{t}), Read.load_map(gave, at, t))
    case Fail{ran}:
      {==}

# A run picked against itself is itself.
def Ran.pick_same(x: Result<&2, &2, nanobend.Ran, nanobend.Run>) -> {laws.Ran.view(laws.Ran.pick(x, x)) == laws.Ran.view(x) : laws.RanView}:
  match x:
    case Done{q}:
      {==}
    case Fail{nanobend.End{why}}:
      {==}
    case Fail{nanobend.Has{v, h}}:
      {==}
    case Fail{nanobend.Tired{s, ks}}:
      {==}
    case Fail{nanobend.Miss{b, t, s, ks, mg, mf}}:
      {==}

def Eng.val(eng: laws.Laws.engine_far(), +at: Nat, +c: nanobend.Val, +f: nanobend.Fun, +a: nanobend.Val, +h: nanobend.Heat, hc: {laws.Val.cell(c) == True{} : Bool}) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, laws.Read.load(a, at, exec.ReadVal{c}), h))) == laws.Ran.view(Ran.loadr(nanobend.Fun.call(f, a, h), at, exec.ReadVal{c})) : laws.RanView}:
  -W = laws.RanView
  +x = nanobend.Fun.call(f, a, h)
  Equal.trans(W,
    laws.Ran.view(laws.Ran.pick(x, nanobend.Fun.call(f, laws.Read.load(a, at, exec.ReadVal{c}), h))),
    laws.Ran.view(laws.Ran.load(x, at, c)),
    laws.Ran.view(Ran.loadr(x, at, exec.ReadVal{c})),
    Equal.trans(W,
      laws.Ran.view(laws.Ran.pick(x, nanobend.Fun.call(f, laws.Read.load(a, at, exec.ReadVal{c}), h))),
      laws.Ran.view(laws.Ran.pick(x, nanobend.Fun.call(f, exec.Val.load(a, at, c), h))),
      laws.Ran.view(laws.Ran.load(x, at, c)),
      Equal.cong(nanobend.Val, W, w => laws.Ran.view(laws.Ran.pick(x, nanobend.Fun.call(f, w, h))), laws.Read.load(a, at, exec.ReadVal{c}), exec.Val.load(a, at, c),
        Equal.sym(nanobend.Val, exec.Val.load(a, at, c), laws.Read.load(a, at, exec.ReadVal{c}), Read.load_val(a, at, c))),
      eng(at, c, f, a, h, hc)),
    Equal.cong(Result<&2, &2, nanobend.Ran, nanobend.Run>, W, w => laws.Ran.view(w), laws.Ran.load(x, at, c), Ran.loadr(x, at, exec.ReadVal{c}), Ran.loadr_val(x, at, c)))

def Eng.map(+at: Nat, +t: state.Tree, +f: nanobend.Fun, +a: nanobend.Val, +h: nanobend.Heat) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, laws.Read.load(a, at, exec.ReadMap{t}), h))) == laws.Ran.view(Ran.loadr(nanobend.Fun.call(f, a, h), at, exec.ReadMap{t})) : laws.RanView}:
  -W = laws.RanView
  +x = nanobend.Fun.call(f, a, h)
  %Read.load_map(a, at, t) : {laws.Ran.view(laws.Ran.pick(x, nanobend.Fun.call(f, _, h))) == laws.Ran.view(Ran.loadr(x, at, exec.ReadMap{t})) : W}
  %Ran.loadr_map(x, at, t) : {laws.Ran.view(laws.Ran.pick(x, x)) == laws.Ran.view(_) : W}
  Ran.pick_same(x)

# The engine at the cell read in, from engine_far: a value's read is a kept
# cell (laws.Read.kept); a map's read leaves every value as it is.
def Eng.from(eng: laws.Laws.engine_far(), +at: Nat, r: exec.Read) -> ({laws.Read.kept(r) == True{} : Bool} -> Eng.r(at, r)):
  match r:
    case exec.ReadVal{+c}:
      hc => f => a => h => Eng.val(eng, at, c, f, a, h, hc)
    case exec.ReadMap{+t}:
      hc => f => a => h => Eng.map(at, t, f, a, h)

# The engine at the cell read in (r, read as the file holds it), from
# engine_far.
def Eng.at(+at: Nat, +r: exec.Read, hk: {laws.Read.kept(r) == True{} : Bool}, +f: nanobend.Fun, +a: nanobend.Val, +h: nanobend.Heat) ->
  {laws.Ran.view(laws.Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, laws.Read.load(a, at, r), h))) == laws.Ran.view(Ran.loadr(nanobend.Fun.call(f, a, h), at, r)) : laws.RanView}:
  Eng.from(engine_far.proof(), at, r)(hk)(f)(a)(h)

def Load.wants(t: state.Tree, +key: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.wants(laws.Tree.load_all(t, at, r), key) == None{} : Maybe<&2, Nat>}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.wants(laws.Tree.load_all(state.Far{b}, at, r), key) == None{} : Maybe<&2, Nat>}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(laws.Tree.load_all(o, at, r), key), u => state.Tree.wants(laws.Tree.load_all(z, at, r), key)) == None{} : Maybe<&2, Nat>}
        ),
        e => Load.wants(o, key, at, r),
        e => Load.wants(z, key, at, r)
      )
    case state.Leaf{age, addr, body}:
      h => {==}
    case state.Void{}:
      h => {==}

# The walk's end with a cell read in is the walk's end with it read in.
def Load.near(t: state.Tree, +key: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.near(laws.Tree.load_all(t, at, r), key) == laws.Tree.load_all(state.Tree.near(t, key), at, r) : state.Tree}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.near(laws.Tree.load_all(state.Far{b}, at, r), key) == state.Void{} : state.Tree}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {word.Bool.if(state.Tree, c, u => state.Tree.near(laws.Tree.load_all(o, at, r), key), u => state.Tree.near(laws.Tree.load_all(z, at, r), key))
            == laws.Tree.load_all(word.Bool.if(state.Tree, c, u => state.Tree.near(o, key), u => state.Tree.near(z, key)), at, r) : state.Tree}
        ),
        e => Load.near(o, key, at, r),
        e => Load.near(z, key, at, r)
      )
    case state.Leaf{age, addr, body}:
      h => {==}
    case state.Void{}:
      h => {==}

# The walk meets as many nodes, and reads the same cells.
def Load.met(t: state.Tree, +key: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.near.met(laws.Tree.load_all(t, at, r), key) == state.Tree.near.met(t, key) : Nat}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.near.met(laws.Tree.load_all(state.Far{b}, at, r), key) == 0n : Nat}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {word.Bool.if(Nat, c, u => 1n+state.Tree.near.met(laws.Tree.load_all(o, at, r), key), u => 1n+state.Tree.near.met(laws.Tree.load_all(z, at, r), key))
            == word.Bool.if(Nat, c, u => 1n+state.Tree.near.met(o, key), u => 1n+state.Tree.near.met(z, key)) : Nat}
        ),
        e => h => Equal.cong(Nat, Nat, x => 1n+x, state.Tree.near.met(laws.Tree.load_all(o, at, r), key), state.Tree.near.met(o, key), Load.met(o, key, at, r)(h)),
        e => h => Equal.cong(Nat, Nat, x => 1n+x, state.Tree.near.met(laws.Tree.load_all(z, at, r), key), state.Tree.near.met(z, key), Load.met(z, key, at, r)(h))
      )
    case state.Leaf{age, addr, body}:
      h => {==}
    case state.Void{}:
      h => {==}

def Load.entry_reads(+at2: Nat, e: state.Entry, +at: Nat, +r: exec.Read) ->
  {state.Entry.reads(at2, laws.Entry.load(e, at, r)) == state.Entry.reads(at2, e) : List<&2, Nat>}:
  match e:
    case state.Cont{coin, main, stat}:
      {==}
    case state.User{key, coin}:
      {==}
    case state.Busy{}:
      {==}

def Load.leaf_reads(
  age: state.Age, +a: hash.Hash, body: state.Entry, +key: hash.Hash, +addr: hash.Hash, +get: Bool, +at: Nat, +r: exec.Read
) -> {
  state.Tree.near.reads(state.Leaf{age, a, laws.Entry.load(body, at, r)}, key, addr, get)
  == state.Tree.near.reads(state.Leaf{age, a, body}, key, addr, get) : List<&2, Nat>
}:
  match age:
    case state.New{}:
      {==}
    case state.Old{+at2}:
      -L = List<&2, Nat>
      Bool.case(
        get && hash.Hash.same(a, addr),
        c => {
          Con{at2, state.Hash.reads(at2, state.Leaf.reads(at2, laws.Entry.load(body, at, r), c))}
          == Con{at2, state.Hash.reads(at2, state.Leaf.reads(at2, body, c))} : L
        },
        e => Equal.cong(L, L, x => Con{at2, state.Hash.reads(at2, Con{at2, x})}, state.Entry.reads(at2, laws.Entry.load(body, at, r)), state.Entry.reads(at2, body), Load.entry_reads(at2, body, at, r)),
        e => {==}
      )

def Load.reads(t: state.Tree, +key: hash.Hash, +addr: hash.Hash, +get: Bool, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.near.reads(laws.Tree.load_all(t, at, r), key, addr, get) == state.Tree.near.reads(t, key, addr, get) : List<&2, Nat>}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.near.reads(laws.Tree.load_all(state.Far{b}, at, r), key, addr, get) == Con{b, Nil{}} : List<&2, Nat>}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      -L = List<&2, Nat>
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {state.Age.reads(age, word.Bool.if(L, c, u => state.Tree.near.reads(laws.Tree.load_all(o, at, r), key, addr, get), u => state.Tree.near.reads(laws.Tree.load_all(z, at, r), key, addr, get)))
            == state.Age.reads(age, word.Bool.if(L, c, u => state.Tree.near.reads(o, key, addr, get), u => state.Tree.near.reads(z, key, addr, get))) : L}
        ),
        e => h => Equal.cong(L, L, x => state.Age.reads(age, x), state.Tree.near.reads(laws.Tree.load_all(o, at, r), key, addr, get), state.Tree.near.reads(o, key, addr, get), Load.reads(o, key, addr, get, at, r)(h)),
        e => h => Equal.cong(L, L, x => state.Age.reads(age, x), state.Tree.near.reads(laws.Tree.load_all(z, at, r), key, addr, get), state.Tree.near.reads(z, key, addr, get), Load.reads(z, key, addr, get, at, r)(h))
      )
    case state.Leaf{age, a, body}:
      h => Load.leaf_reads(age, a, body, key, addr, get, at, r)
    case state.Void{}:
      h => {==}

def Entry.mload(m: Maybe<&2, state.Entry>, +at: Nat, +r: exec.Read) -> Maybe<&2, state.Entry>:
  match m:
    case Some{e}:
      Some{laws.Entry.load(e, at, r)}
    case None{}:
      None{}

def Load.get_if(body: state.Entry, same: Bool, +at: Nat, +r: exec.Read) ->
  {state.Tree.get.if(laws.Entry.load(body, at, r), same) == Entry.mload(state.Tree.get.if(body, same), at, r) : Maybe<&2, state.Entry>}:
  match same:
    case True{}:
      {==}
    case False{}:
      {==}

# What a walk all in memory finds, with a cell read in: what it found, with
# that cell read in.
def Load.get(t: state.Tree, +key: hash.Hash, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  -E = Maybe<&2, state.Entry>
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.get.go(state.Tree.near(laws.Tree.load_all(t, at, r), key), addr) == Entry.mload(state.Tree.get.go(state.Tree.near(t, key), addr), at, r) : E}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.get.go(state.Tree.near(laws.Tree.load_all(state.Far{b}, at, r), key), addr) == None{} : Maybe<&2, state.Entry>}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {state.Tree.get.go(word.Bool.if(state.Tree, c, u => state.Tree.near(laws.Tree.load_all(o, at, r), key), u => state.Tree.near(laws.Tree.load_all(z, at, r), key)), addr)
            == Entry.mload(state.Tree.get.go(word.Bool.if(state.Tree, c, u => state.Tree.near(o, key), u => state.Tree.near(z, key)), addr), at, r) : Maybe<&2, state.Entry>}
        ),
        e => Load.get(o, key, addr, at, r),
        e => Load.get(z, key, addr, at, r)
      )
    case state.Leaf{age, +a, body}:
      h => Load.get_if(body, hash.Hash.same(a, addr), at, r)
    case state.Void{}:
      h => {==}

# The split a set walks to is the same with a cell read in.
def Load.split(t: state.Tree, +key: hash.Hash, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.State.set.go(state.Tree.near(laws.Tree.load_all(t, at, r), key), addr, key) == state.State.set.go(state.Tree.near(t, key), addr, key) : Nat}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.State.set.go(state.Tree.near(laws.Tree.load_all(state.Far{b}, at, r), key), addr, key) == 256n : Nat}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {state.State.set.go(word.Bool.if(state.Tree, c, u => state.Tree.near(laws.Tree.load_all(o, at, r), key), u => state.Tree.near(laws.Tree.load_all(z, at, r), key)), addr, key)
            == state.State.set.go(word.Bool.if(state.Tree, c, u => state.Tree.near(o, key), u => state.Tree.near(z, key)), addr, key) : Nat}
        ),
        e => Load.split(o, key, addr, at, r),
        e => Load.split(z, key, addr, at, r)
      )
    case state.Leaf{age, a, body}:
      h => {==}
    case state.Void{}:
      h => {==}

def Load.set_new(-whole: state.Tree, +split: Nat, -leaf: state.Tree, side: Bool, +at: Nat, +r: exec.Read) ->
  {state.Tree.set.new(laws.Tree.load_all(whole, at, r), split, laws.Tree.load_all(leaf, at, r), side) == laws.Tree.load_all(state.Tree.set.new(whole, split, leaf, side), at, r) : state.Tree}:
  match side:
    case True{}:
      {==}
    case False{}:
      {==}

# A set at the end of a walk all in memory, with a cell read in: the set with
# it read in (the whole beside the new leaf is a leaf or a node, never far).
def Load.set_end_leaf(
  -k: state.Age, -a: hash.Hash, -b: state.Entry, +split: Nat, +key: hash.Hash, +addr: hash.Hash, -body: state.Entry, same: Bool, +at: Nat, +r: exec.Read
) -> {
  state.Tree.set.end(laws.Tree.load_all(state.Leaf{k, a, b}, at, r), split, key, addr, laws.Entry.load(body, at, r), same)
  == laws.Tree.load_all(state.Tree.set.end(state.Leaf{k, a, b}, split, key, addr, body, same), at, r) : state.Tree
}:
  match same:
    case True{}:
      {==}
    case False{}:
      Load.set_new(state.Leaf{k, a, b}, split, state.Leaf{state.New{}, addr, body}, hash.Hash.bit(key, split), at, r)

def Load.set_end_node(
  -k: state.Age, +bit: Nat, -z: state.Tree, -o: state.Tree, +split: Nat, +key: hash.Hash, +addr: hash.Hash, -body: state.Entry, same: Bool, +at: Nat, +r: exec.Read
) -> {
  state.Tree.set.end(laws.Tree.load_all(state.Node{k, bit, z, o}, at, r), split, key, addr, laws.Entry.load(body, at, r), same)
  == laws.Tree.load_all(state.Tree.set.end(state.Node{k, bit, z, o}, split, key, addr, body, same), at, r) : state.Tree
}:
  match same:
    case True{}:
      Load.set_new(state.Node{k, bit, z, o}, split, state.Leaf{state.New{}, addr, body}, hash.Hash.bit(key, split), at, r)
    case False{}:
      Load.set_new(state.Node{k, bit, z, o}, split, state.Leaf{state.New{}, addr, body}, hash.Hash.bit(key, split), at, r)

def Load.set_if(
  -kept: state.Age, +bit: Nat, -zero: state.Tree, -one: state.Tree, +split: Nat, +key: hash.Hash, +addr: hash.Hash, -body: state.Entry,
  below: Bool, side: Bool, +at: Nat, +r: exec.Read,
  hz: {state.Tree.wants(zero, key) == None{} : Maybe<&2, Nat>} ->
    {state.Tree.set(laws.Tree.load_all(zero, at, r), split, key, addr, laws.Entry.load(body, at, r)) == laws.Tree.load_all(state.Tree.set(zero, split, key, addr, body), at, r) : state.Tree},
  ho: {state.Tree.wants(one, key) == None{} : Maybe<&2, Nat>} ->
    {state.Tree.set(laws.Tree.load_all(one, at, r), split, key, addr, laws.Entry.load(body, at, r)) == laws.Tree.load_all(state.Tree.set(one, split, key, addr, body), at, r) : state.Tree}
) -> (
  {word.Bool.if(Maybe<&2, Nat>, side, u => state.Tree.wants(one, key), u => state.Tree.wants(zero, key)) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.set.if(kept, bit, laws.Tree.load_all(zero, at, r), laws.Tree.load_all(one, at, r), split, key, addr, laws.Entry.load(body, at, r),
     u => state.Tree.set(laws.Tree.load_all(zero, at, r), split, key, addr, laws.Entry.load(body, at, r)),
     u => state.Tree.set(laws.Tree.load_all(one, at, r), split, key, addr, laws.Entry.load(body, at, r)), below, side)
   == laws.Tree.load_all(state.Tree.set.if(kept, bit, zero, one, split, key, addr, body,
     u => state.Tree.set(zero, split, key, addr, body),
     u => state.Tree.set(one, split, key, addr, body), below, side), at, r) : state.Tree}
):
  match below side:
    case True{} True{}:
      h => Equal.cong(state.Tree, state.Tree, x => state.Node{state.New{}, bit, laws.Tree.load_all(zero, at, r), x},
        state.Tree.set(laws.Tree.load_all(one, at, r), split, key, addr, laws.Entry.load(body, at, r)), laws.Tree.load_all(state.Tree.set(one, split, key, addr, body), at, r), ho(h))
    case True{} False{}:
      h => Equal.cong(state.Tree, state.Tree, x => state.Node{state.New{}, bit, x, laws.Tree.load_all(one, at, r)},
        state.Tree.set(laws.Tree.load_all(zero, at, r), split, key, addr, laws.Entry.load(body, at, r)), laws.Tree.load_all(state.Tree.set(zero, split, key, addr, body), at, r), hz(h))
    case False{} side:
      h => Load.set_end_node(kept, bit, zero, one, split, key, addr, body, Nat.is_eq(split, 256n), at, r)

# A set whose walk is all in memory, with a cell read in: the set, with it
# read in.
def Load.tset(t: state.Tree, +split: Nat, +key: hash.Hash, +addr: hash.Hash, -body: state.Entry, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.set(laws.Tree.load_all(t, at, r), split, key, addr, laws.Entry.load(body, at, r)) == laws.Tree.load_all(state.Tree.set(t, split, key, addr, body), at, r) : state.Tree}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.Tree.set(laws.Tree.load_all(state.Far{b}, at, r), split, key, addr, laws.Entry.load(body, at, r)) == state.Leaf{state.New{}, addr, laws.Entry.load(body, at, r)} : state.Tree}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{kept, +bit, zero, one}:
      Load.set_if(kept, bit, zero, one, split, key, addr, body, Nat.is_lt(bit, split), hash.Hash.bit(key, bit), at, r,
        Load.tset(zero, split, key, addr, body, at, r), Load.tset(one, split, key, addr, body, at, r))
    case state.Leaf{k, a, b}:
      h => Load.set_end_leaf(k, a, b, split, key, addr, body, Nat.is_eq(split, 256n), at, r)
    case state.Void{}:
      h => {==}

# State.set, with a cell read in: the same set, with it read in.
def Load.set(+root: state.Tree, +addr: hash.Hash, -e: state.Entry, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} ->
  {state.State.set(laws.Tree.load_all(root, at, r), addr, laws.Entry.load(e, at, r)) == laws.Tree.load_all(state.State.set(root, addr, e), at, r) : state.Tree}
):
  +key = state.Hash.key(addr)
  -T = state.Tree
  +s1 = state.State.set.go(state.Tree.near(laws.Tree.load_all(root, at, r), key), addr, key)
  +s0 = state.State.set.go(state.Tree.near(root, key), addr, key)
  -G = {state.Tree.set(laws.Tree.load_all(root, at, r), s1, key, addr, laws.Entry.load(e, at, r)) == laws.Tree.load_all(state.Tree.set(root, s0, key, addr, e), at, r) : T}
  h => Equal.twice(Maybe<&2, Nat>, state.Tree.wants(root, key), None{}, G, h)(h1 => h2 =>
    Equal.trans(T,
      state.Tree.set(laws.Tree.load_all(root, at, r), s1, key, addr, laws.Entry.load(e, at, r)),
      state.Tree.set(laws.Tree.load_all(root, at, r), s0, key, addr, laws.Entry.load(e, at, r)),
      laws.Tree.load_all(state.Tree.set(root, s0, key, addr, e), at, r),
      Equal.cong(Nat, T, x => state.Tree.set(laws.Tree.load_all(root, at, r), x, key, addr, laws.Entry.load(e, at, r)), s1, s0, Load.split(root, key, addr, at, r)(h1)),
      Load.tset(root, s0, key, addr, e, at, r)(h2)))

# A cell as the file holds it is kept as it is: no cell written.
def Val.kept_top(v: nanobend.Val, +end: Nat) -> (
  {laws.Val.top_kept(v) == True{} : Bool} -> {nanobend.Val.kept(v, end) == nanobend.Wrote{v, end} : nanobend.Wrote}
):
  match v:
    case nanobend.VTup{nanobend.CKept{a}, x, y}:
      h => {==}
    case nanobend.VTup{nanobend.CBare{}, x, y}:
      h => Empty.absurd({nanobend.Val.kept(nanobend.VTup{nanobend.CBare{}, x, y}, end) == nanobend.Wrote{nanobend.VTup{nanobend.CBare{}, x, y}, end} : nanobend.Wrote}, Bool.clash(h))
    case nanobend.VTup{nanobend.CBorn{a}, x, y}:
      h => Empty.absurd({nanobend.Val.kept(nanobend.VTup{nanobend.CBorn{a}, x, y}, end) == nanobend.Wrote{nanobend.VTup{nanobend.CBorn{a}, x, y}, end} : nanobend.Wrote}, Bool.clash(h))
    case nanobend.VInj{nanobend.CKept{a}, x, y}:
      h => {==}
    case nanobend.VInj{nanobend.CBare{}, x, y}:
      h => Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.inj(nanobend.CBare{}, x, w),
        nanobend.Val.kept(y, end), nanobend.Wrote{y, end}, Val.kept_top(y, end)(h))
    case nanobend.VInj{nanobend.CBorn{a}, x, y}:
      h => Empty.absurd({nanobend.Val.kept(nanobend.VInj{nanobend.CBorn{a}, x, y}, end) == nanobend.Wrote{nanobend.VInj{nanobend.CBorn{a}, x, y}, end} : nanobend.Wrote}, Bool.clash(h))
    case nanobend.VRow{n, bits, a}:
      h => Empty.absurd({nanobend.Val.kept(nanobend.VRow{n, bits, a}, end) == nanobend.Wrote{nanobend.VRow{n, bits, a}, end} : nanobend.Wrote}, Bool.clash(h))
    case nanobend.VFar{a, t}:
      h => {==}
    case nanobend.VOne{}:
      h => {==}
    case nanobend.VNum{x}:
      h => Empty.absurd({nanobend.Val.kept(nanobend.VNum{x}, end) == nanobend.Wrote{nanobend.VNum{x}, end} : nanobend.Wrote}, Bool.clash(h))

def Tree.kept_top(t: state.Tree, +end: Nat) -> (
  {laws.Tree.top_kept(t) == True{} : Bool} -> {state.Tree.kept(t, end) == state.Grown{t, end} : state.Grown}
):
  match t:
    case state.Void{}:
      h => {==}
    case state.Far{a}:
      h => {==}
    case state.Leaf{state.Old{a}, addr, b}:
      h => {==}
    case state.Leaf{state.New{}, addr, b}:
      h => Empty.absurd({state.Tree.kept(state.Leaf{state.New{}, addr, b}, end) == state.Grown{state.Leaf{state.New{}, addr, b}, end} : state.Grown}, Bool.clash(h))
    case state.Node{state.Old{a}, bit, z, o}:
      h => {==}
    case state.Node{state.New{}, bit, z, o}:
      h => Empty.absurd({state.Tree.kept(state.Node{state.New{}, bit, z, o}, end) == state.Grown{state.Node{state.New{}, bit, z, o}, end} : state.Grown}, Bool.clash(h))

def Wrote.load(w: nanobend.Wrote, +at: Nat, +r: exec.Read) -> nanobend.Wrote:
  match w:
    case nanobend.Wrote{v, end}:
      nanobend.Wrote{laws.Read.load(v, at, r), end}

def Load.tup2(+k: Nat, a: nanobend.Val, w: nanobend.Wrote, +at: Nat, +r: exec.Read) -> {
  nanobend.Val.kept.tup2(k, laws.Read.load(a, at, r), Wrote.load(w, at, r)) == Wrote.load(nanobend.Val.kept.tup2(k, a, w), at, r) : nanobend.Wrote
}:
  match w:
    case nanobend.Wrote{b, end}:
      {==}

def Load.tup(
  +k: Nat, w: nanobend.Wrote, kb: Nat -> nanobend.Wrote, -kb2: Nat -> nanobend.Wrote, +at: Nat, +r: exec.Read,
  hb: @e: Nat -> {kb2(e) == Wrote.load(kb(e), at, r) : nanobend.Wrote}
) -> {
  nanobend.Val.kept.tup(k, Wrote.load(w, at, r), kb2) == Wrote.load(nanobend.Val.kept.tup(k, w, kb), at, r) : nanobend.Wrote
}:
  match w:
    case nanobend.Wrote{a, +end}:
      -W = nanobend.Wrote
      %Equal.sym(W, kb2(end), Wrote.load(kb(end), at, r), hb(end)) : {nanobend.Val.kept.tup2(k, laws.Read.load(a, at, r), _) == Wrote.load(nanobend.Val.kept.tup2(k, a, kb(end)), at, r) : W}
      Load.tup2(k, a, kb(end), at, r)

def Load.inj(c2: nanobend.Cell, x: Bool, w: nanobend.Wrote, +at: Nat, +r: exec.Read) -> {
  nanobend.Val.kept.inj(c2, x, Wrote.load(w, at, r)) == Wrote.load(nanobend.Val.kept.inj(c2, x, w), at, r) : nanobend.Wrote
}:
  match w:
    case nanobend.Wrote{a, end}:
      {==}

def Load.bare(n: Nat, +bits: U32, v: nanobend.Val, +at: Nat, +r: exec.Read) -> {
  nanobend.Val.bare(n, bits, laws.Read.load(v, at, r)) == laws.Read.load(nanobend.Val.bare(n, bits, v), at, r) : nanobend.Val
}:
  match n:
    case 0n:
      {==}
    case 1n+(+m):
      Load.bare(m, bits, nanobend.VInj{nanobend.CBare{}, nanobend.Val.bit(bits, m), v}, at, r)

def Load.row(n: Nat, +bits: U32, w: nanobend.Wrote, +at: Nat, +r: exec.Read) -> {
  nanobend.Val.kept.row(n, bits, Wrote.load(w, at, r)) == Wrote.load(nanobend.Val.kept.row(n, bits, w), at, r) : nanobend.Wrote
}:
  match w:
    case nanobend.Wrote{a, end}:
      Equal.cong(nanobend.Val, nanobend.Wrote, x => nanobend.Wrote{x, end},
        nanobend.Val.bare(n, bits, laws.Read.load(a, at, r)), laws.Read.load(nanobend.Val.bare(n, bits, a), at, r), Load.bare(n, bits, a, at, r))

# A far part kept with a cell read in: kept as it is (a value's read is a
# cell as the file holds it; a map's read leaves the part far).
def Load.far_kept(r: exec.Read, +at: Nat, +b: Nat, t: U32, +end: Nat, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) -> {
  nanobend.Val.kept(laws.Read.far(r, at, b, t), end) == nanobend.Wrote{laws.Read.far(r, at, b, t), end} : nanobend.Wrote
}:
  match r:
    case exec.ReadVal{+c}:
      Bool.case(
        Nat.is_eq(at, b),
        q => {nanobend.Val.kept(Bool.pick(nanobend.Val, q, c, nanobend.VFar{b, t}), end) == nanobend.Wrote{Bool.pick(nanobend.Val, q, c, nanobend.VFar{b, t}), end} : nanobend.Wrote},
        e => Val.kept_top(c, end)(hc),
        e => {==}
      )
    case exec.ReadMap{n}:
      {==}

# A value kept with a cell read in (the cell as the file holds it): the
# value kept, with the cell read in; the same cells written.
def Load.val_kept(v: nanobend.Val, +end: Nat, +at: Nat, +r: exec.Read, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) -> {
  nanobend.Val.kept(laws.Read.load(v, at, r), end) == Wrote.load(nanobend.Val.kept(v, end), at, r) : nanobend.Wrote
}:
  match v:
    case nanobend.VTup{nanobend.CKept{+a}, +x, +y}:
      {==}
    case nanobend.VTup{nanobend.CBare{}, +x, +y}:
      +k = end
      -G = {nanobend.Val.kept(laws.Read.load(nanobend.VTup{nanobend.CBare{}, x, y}, at, r), k) == Wrote.load(nanobend.Val.kept(nanobend.VTup{nanobend.CBare{}, x, y}, k), at, r) : nanobend.Wrote}
      Equal.twice(Bool, laws.Val.top_kept(laws.Read.val(r)), True{}, G, hc)(h1 => h2 => Equal.trans(nanobend.Wrote,
        nanobend.Val.kept.tup(k, nanobend.Val.kept(laws.Read.load(x, at, r), 1n+k), e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
        nanobend.Val.kept.tup(k, Wrote.load(nanobend.Val.kept(x, 1n+k), at, r), e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
        Wrote.load(nanobend.Val.kept.tup(k, nanobend.Val.kept(x, 1n+k), e => nanobend.Val.kept(y, e)), at, r),
        Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.tup(k, w, e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
          nanobend.Val.kept(laws.Read.load(x, at, r), 1n+k), Wrote.load(nanobend.Val.kept(x, 1n+k), at, r), Load.val_kept(x, 1n+k, at, r, h1)),
        Load.tup(k, nanobend.Val.kept(x, 1n+k), e => nanobend.Val.kept(y, e), e => nanobend.Val.kept(laws.Read.load(y, at, r), e), at, r,
          e => Load.val_kept(y, e, at, r, h2))))
    case nanobend.VTup{nanobend.CBorn{+a}, +x, +y}:
      +k = end
      -G = {nanobend.Val.kept(laws.Read.load(nanobend.VTup{nanobend.CBorn{a}, x, y}, at, r), k) == Wrote.load(nanobend.Val.kept(nanobend.VTup{nanobend.CBorn{a}, x, y}, k), at, r) : nanobend.Wrote}
      Equal.twice(Bool, laws.Val.top_kept(laws.Read.val(r)), True{}, G, hc)(h1 => h2 => Equal.trans(nanobend.Wrote,
        nanobend.Val.kept.tup(k, nanobend.Val.kept(laws.Read.load(x, at, r), 1n+k), e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
        nanobend.Val.kept.tup(k, Wrote.load(nanobend.Val.kept(x, 1n+k), at, r), e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
        Wrote.load(nanobend.Val.kept.tup(k, nanobend.Val.kept(x, 1n+k), e => nanobend.Val.kept(y, e)), at, r),
        Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.tup(k, w, e => nanobend.Val.kept(laws.Read.load(y, at, r), e)),
          nanobend.Val.kept(laws.Read.load(x, at, r), 1n+k), Wrote.load(nanobend.Val.kept(x, 1n+k), at, r), Load.val_kept(x, 1n+k, at, r, h1)),
        Load.tup(k, nanobend.Val.kept(x, 1n+k), e => nanobend.Val.kept(y, e), e => nanobend.Val.kept(laws.Read.load(y, at, r), e), at, r,
          e => Load.val_kept(y, e, at, r, h2))))
    case nanobend.VInj{nanobend.CKept{+a}, +x, +y}:
      {==}
    case nanobend.VInj{nanobend.CBare{}, +x, +y}:
      Equal.trans(nanobend.Wrote,
        nanobend.Val.kept.inj(nanobend.CBare{}, x, nanobend.Val.kept(laws.Read.load(y, at, r), end)),
        nanobend.Val.kept.inj(nanobend.CBare{}, x, Wrote.load(nanobend.Val.kept(y, end), at, r)),
        Wrote.load(nanobend.Val.kept.inj(nanobend.CBare{}, x, nanobend.Val.kept(y, end)), at, r),
        Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.inj(nanobend.CBare{}, x, w), nanobend.Val.kept(laws.Read.load(y, at, r), end), Wrote.load(nanobend.Val.kept(y, end), at, r), Load.val_kept(y, end, at, r, hc)),
        Load.inj(nanobend.CBare{}, x, nanobend.Val.kept(y, end), at, r))
    case nanobend.VInj{nanobend.CBorn{+a}, +x, +y}:
      +k = end
      Equal.trans(nanobend.Wrote,
        nanobend.Val.kept.inj(nanobend.CKept{k}, x, nanobend.Val.kept(laws.Read.load(y, at, r), 1n+k)),
        nanobend.Val.kept.inj(nanobend.CKept{k}, x, Wrote.load(nanobend.Val.kept(y, 1n+k), at, r)),
        Wrote.load(nanobend.Val.kept.inj(nanobend.CKept{k}, x, nanobend.Val.kept(y, 1n+k)), at, r),
        Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.inj(nanobend.CKept{k}, x, w), nanobend.Val.kept(laws.Read.load(y, at, r), 1n+k), Wrote.load(nanobend.Val.kept(y, 1n+k), at, r), Load.val_kept(y, 1n+k, at, r, hc)),
        Load.inj(nanobend.CKept{k}, x, nanobend.Val.kept(y, 1n+k), at, r))
    case nanobend.VRow{+n, +bits, +y}:
      Equal.trans(nanobend.Wrote,
        nanobend.Val.kept.row(n, bits, nanobend.Val.kept(laws.Read.load(y, at, r), end)),
        nanobend.Val.kept.row(n, bits, Wrote.load(nanobend.Val.kept(y, end), at, r)),
        Wrote.load(nanobend.Val.kept.row(n, bits, nanobend.Val.kept(y, end)), at, r),
        Equal.cong(nanobend.Wrote, nanobend.Wrote, w => nanobend.Val.kept.row(n, bits, w), nanobend.Val.kept(laws.Read.load(y, at, r), end), Wrote.load(nanobend.Val.kept(y, end), at, r), Load.val_kept(y, end, at, r, hc)),
        Load.row(n, bits, nanobend.Val.kept(y, end), at, r))
    case nanobend.VFar{+b, t}:
      Load.far_kept(r, at, b, t, end, hc)
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{x}:
      {==}

def Read.kept_tree(r: exec.Read) -> ({laws.Read.kept(r) == True{} : Bool} -> {laws.Tree.top_kept(laws.Read.tree(r)) == True{} : Bool}):
  match r:
    case exec.ReadMap{t}:
      h => h
    case exec.ReadVal{v}:
      h => {==}

# A kept cell is a cell as the file holds it.
def Cell.top(v: nanobend.Val) -> ({laws.Val.cell(v) == True{} : Bool} -> {laws.Val.top_kept(v) == True{} : Bool}):
  match v:
    case nanobend.VTup{nanobend.CKept{k}, a, b}:
      h => {==}
    case nanobend.VTup{nanobend.CBare{}, a, b}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VTup{nanobend.CBare{}, a, b}) == True{} : Bool}, Bool.clash(h))
    case nanobend.VTup{nanobend.CBorn{k}, a, b}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VTup{nanobend.CBorn{k}, a, b}) == True{} : Bool}, Bool.clash(h))
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      h => {==}
    case nanobend.VInj{nanobend.CBare{}, x, a}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VInj{nanobend.CBare{}, x, a}) == True{} : Bool}, Bool.clash(h))
    case nanobend.VInj{nanobend.CBorn{k}, x, a}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VInj{nanobend.CBorn{k}, x, a}) == True{} : Bool}, Bool.clash(h))
    case nanobend.VRow{n, bits, a}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VRow{n, bits, a}) == True{} : Bool}, Bool.clash(h))
    case nanobend.VFar{a, t}:
      h => {==}
    case nanobend.VOne{}:
      h => {==}
    case nanobend.VNum{x}:
      h => Empty.absurd({laws.Val.top_kept(nanobend.VNum{x}) == True{} : Bool}, Bool.clash(h))

def Read.kept_val(r: exec.Read) -> ({laws.Read.kept(r) == True{} : Bool} -> {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}):
  match r:
    case exec.ReadMap{t}:
      h => {==}
    case exec.ReadVal{v}:
      Cell.top(v)

def Grown.load(g: state.Grown, +at: Nat, +r: exec.Read) -> state.Grown:
  match g:
    case state.Grown{t, end}:
      state.Grown{laws.Tree.load_all(t, at, r), end}

def Filled.load(f: state.Filled, +at: Nat, +r: exec.Read) -> state.Filled:
  match f:
    case state.Filled{e, end}:
      state.Filled{laws.Entry.load(e, at, r), end}

def Load.cont(-coin: word.U64, -main: word.U64, w: nanobend.Wrote, +at: Nat, +r: exec.Read) -> {
  state.Entry.cont(coin, main, Wrote.load(w, at, r)) == Filled.load(state.Entry.cont(coin, main, w), at, r) : state.Filled
}:
  match w:
    case nanobend.Wrote{v, end}:
      {==}

# An entry kept with a cell read in: the entry kept, with it read in.
def Load.entry_kept(e: state.Entry, +end: Nat, +at: Nat, +r: exec.Read, h: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) -> {
  state.Entry.kept(laws.Entry.load(e, at, r), end) == Filled.load(state.Entry.kept(e, end), at, r) : state.Filled
}:
  match e:
    case state.Cont{+coin, +main, +stat}:
      -F = state.Filled
      -W = nanobend.Wrote
      Equal.trans(F,
        state.Entry.cont(coin, main, nanobend.Val.kept(laws.Read.load(stat, at, r), 2n+end)),
        state.Entry.cont(coin, main, Wrote.load(nanobend.Val.kept(stat, 2n+end), at, r)),
        Filled.load(state.Entry.cont(coin, main, nanobend.Val.kept(stat, 2n+end)), at, r),
        Equal.cong(W, F, w => state.Entry.cont(coin, main, w), nanobend.Val.kept(laws.Read.load(stat, at, r), 2n+end), Wrote.load(nanobend.Val.kept(stat, 2n+end), at, r), Load.val_kept(stat, 2n+end, at, r, h)),
        Load.cont(coin, main, nanobend.Val.kept(stat, 2n+end), at, r))
    case state.User{key, coin}:
      {==}
    case state.Busy{}:
      {==}

def Load.leaf_kept(+k: Nat, -addr: hash.Hash, f: state.Filled, +at: Nat, +r: exec.Read) -> {
  state.Tree.leaf.kept(k, addr, Filled.load(f, at, r)) == Grown.load(state.Tree.leaf.kept(k, addr, f), at, r) : state.Grown
}:
  match f:
    case state.Filled{e, end}:
      {==}

def Load.node_end(+k: Nat, -bit: Nat, -zero: state.Tree, g: state.Grown, +at: Nat, +r: exec.Read) -> {
  state.Tree.node.end(k, bit, laws.Tree.load_all(zero, at, r), Grown.load(g, at, r)) == Grown.load(state.Tree.node.end(k, bit, zero, g), at, r) : state.Grown
}:
  match g:
    case state.Grown{one, end}:
      {==}

def Load.node_kept(
  +k: Nat, -bit: Nat, g: state.Grown, rest: Nat -> state.Grown, -rest2: Nat -> state.Grown, +at: Nat, +r: exec.Read,
  hr: @e: Nat -> {rest2(e) == Grown.load(rest(e), at, r) : state.Grown}
) -> {
  state.Tree.node.kept(k, bit, Grown.load(g, at, r), rest2) == Grown.load(state.Tree.node.kept(k, bit, g, rest), at, r) : state.Grown
}:
  match g:
    case state.Grown{zero, +end}:
      -G = state.Grown
      %Equal.sym(G, rest2(end), Grown.load(rest(end), at, r), hr(end)) : {state.Tree.node.end(k, bit, laws.Tree.load_all(zero, at, r), _) == Grown.load(state.Tree.node.end(k, bit, zero, rest(end)), at, r) : G}
      Load.node_end(k, bit, zero, rest(end), at, r)

# A tree kept with a cell read in (the cell as the file holds it): the tree
# kept, with it read in; the same cells written.
def Load.tree_kept(t: state.Tree, +end: Nat, +at: Nat, +r: exec.Read, h: {laws.Read.kept(r) == True{} : Bool}) -> {
  state.Tree.kept(laws.Tree.load_all(t, at, r), end) == Grown.load(state.Tree.kept(t, end), at, r) : state.Grown
}:
  match t:
    case state.Void{}:
      {==}
    case state.Leaf{state.Old{+a}, +addr, +body}:
      {==}
    case state.Leaf{state.New{}, +addr, +body}:
      +k = end
      -G = state.Grown
      -F = state.Filled
      Equal.trans(G,
        state.Tree.leaf.kept(k, addr, state.Entry.kept(laws.Entry.load(body, at, r), 4n+k)),
        state.Tree.leaf.kept(k, addr, Filled.load(state.Entry.kept(body, 4n+k), at, r)),
        Grown.load(state.Tree.leaf.kept(k, addr, state.Entry.kept(body, 4n+k)), at, r),
        Equal.cong(F, G, f => state.Tree.leaf.kept(k, addr, f), state.Entry.kept(laws.Entry.load(body, at, r), 4n+k), Filled.load(state.Entry.kept(body, 4n+k), at, r),
          Load.entry_kept(body, 4n+k, at, r, Read.kept_val(r)(h))),
        Load.leaf_kept(k, addr, state.Entry.kept(body, 4n+k), at, r))
    case state.Node{state.Old{+a}, +bit, +z, +o}:
      {==}
    case state.Far{+b}:
      Bool.case(
        Nat.is_eq(at, b),
        q => {state.Tree.kept(Bool.pick(state.Tree, q, laws.Read.tree(r), state.Far{b}), end) == state.Grown{Bool.pick(state.Tree, q, laws.Read.tree(r), state.Far{b}), end} : state.Grown},
        e => Tree.kept_top(laws.Read.tree(r), end)(Read.kept_tree(r)(h)),
        e => {==}
      )
    case state.Node{state.New{}, +bit, +z, +o}:
      +k = end
      -G = state.Grown
      Equal.twice(Bool, laws.Read.kept(r), True{}, {state.Tree.kept(laws.Tree.load_all(state.Node{state.New{}, bit, z, o}, at, r), k) == Grown.load(state.Tree.kept(state.Node{state.New{}, bit, z, o}, k), at, r) : G}, h)(h1 => h2 =>
        Equal.trans(G,
          state.Tree.node.kept(k, bit, state.Tree.kept(laws.Tree.load_all(z, at, r), 1n+k), e => state.Tree.kept(laws.Tree.load_all(o, at, r), e)),
          state.Tree.node.kept(k, bit, Grown.load(state.Tree.kept(z, 1n+k), at, r), e => state.Tree.kept(laws.Tree.load_all(o, at, r), e)),
          Grown.load(state.Tree.node.kept(k, bit, state.Tree.kept(z, 1n+k), e => state.Tree.kept(o, e)), at, r),
          Equal.cong(G, G, g => state.Tree.node.kept(k, bit, g, e => state.Tree.kept(laws.Tree.load_all(o, at, r), e)),
            state.Tree.kept(laws.Tree.load_all(z, at, r), 1n+k), Grown.load(state.Tree.kept(z, 1n+k), at, r), Load.tree_kept(z, 1n+k, at, r, h1)),
          Load.node_kept(k, bit, state.Tree.kept(z, 1n+k), e => state.Tree.kept(o, e), e => state.Tree.kept(laws.Tree.load_all(o, at, r), e), at, r,
            e => Load.tree_kept(o, e, at, r, h2))))

# Exec
# ----

def Calls.load(w: List<&2, exec.Call>, +at: Nat, +r: exec.Read) -> List<&2, exec.Call>:
  match w:
    case Nil{}:
      Nil{}
    case exec.Call{self, from, main, coin, stat} <> w:
      exec.Call{self, from, main, coin, laws.Read.load(stat, at, r)} <> Calls.load(w, at, r)

def Calls.load1(c: exec.Call, +at: Nat, +r: exec.Read) -> exec.Call:
  match c:
    case exec.Call{self, from, main, coin, stat}:
      exec.Call{self, from, main, coin, laws.Read.load(stat, at, r)}

def Exec.load(e: exec.Exec, +at: Nat, +r: exec.Read) -> exec.Exec:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      exec.Exec{book, laws.Tree.load_all(root, at, r), high, heat, code, Calls.load(wait, at, r), main, laws.Read.load(gave, at, r), sent}

def Res.load(x: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read) -> Result<&2, &2, exec.Stop, exec.Exec>:
  match x:
    case Done{e}:
      Done{Exec.load(e, at, r)}
    case Fail{s}:
      Fail{s}

# A step ended: it gave its Exec, or failed (Why); not a stop for a cell.
def Res.ends(x: Result<&2, &2, exec.Stop, exec.Exec>) -> Type:
  match x:
    case Done{e}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{s}:
      Empty

# y is x with the cell read in, if x ended.
def Comm(x: Result<&2, &2, exec.Stop, exec.Exec>, y: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read) -> Type:
  Res.ends(x) -> {y == Res.load(x, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}

def Comm.bind(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>,
  -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -k2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r),
  hk: @e: exec.Exec -> Comm(k(e), k2(Exec.load(e, at, r)), at, r)
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, x, k),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2), at, r
):
  match x:
    case Done{e}:
      h => 
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Done{Exec.load(e, at, r)}, hx(Unit{})) : {Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, _, k2) == Res.load(k(e), at, r) : Result<&2, &2, exec.Stop, exec.Exec>}
        hk(e)(h)
    case Fail{exec.Why{w}}:
      h =>
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) : {Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, _, k2) == Fail{exec.Why{w}} : Result<&2, &2, exec.Stop, exec.Exec>}
        {==}
    case Fail{exec.Want{a, k1}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Want{a, k1}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Lack{a, t}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Lack{a, t}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Stall{a, t, ran, e1, th}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Hold{a, w, tu}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Hold{a, w, tu}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Wants{a, k1}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Wants{a, k1}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)

def Comm.done(-e: exec.Exec, -e2: exec.Exec, +at: Nat, +r: exec.Read, h: {e2 == Exec.load(e, at, r) : exec.Exec}) ->
  Comm(Done{e}, Done{e2}, at, r):
  u => Equal.cong(exec.Exec, Result<&2, &2, exec.Stop, exec.Exec>, x => Done{x}, e2, Exec.load(e, at, r), h)

def Comm.why(-w: String, +at: Nat, +r: exec.Read) -> Comm(Fail{exec.Why{w}}, Fail{exec.Why{w}}, at, r):
  u => {==}

def Comm.pick(
  c: Bool, -x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>,
  -x2: Result<&2, &2, exec.Stop, exec.Exec>, -y2: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read,
  hx: Comm(x, x2, at, r), hy: Comm(y, y2, at, r)
) -> Comm(Bool.pick(Result<&2, &2, exec.Stop, exec.Exec>, c, x, y), Bool.pick(Result<&2, &2, exec.Stop, exec.Exec>, c, x2, y2), at, r):
  match c:
    case True{}:
      hx
    case False{}:
      hy

def Comm.if(
  c: Bool, -x: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -y: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -x2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -y2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read,
  hx: Comm(x(Unit{}), x2(Unit{}), at, r), hy: Comm(y(Unit{}), y2(Unit{}), at, r)
) -> Comm(word.Bool.if(Result<&2, &2, exec.Stop, exec.Exec>, c, x, y), word.Bool.if(Result<&2, &2, exec.Stop, exec.Exec>, c, x2, y2), at, r):
  match c:
    case True{}:
      hx
    case False{}:
      hy

def Load.work(e: exec.Exec, +at: Nat, +r: exec.Read) -> {exec.Exec.work(Exec.load(e, at, r)) == exec.Exec.work(e) : Nat}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.cells(e: exec.Exec, +at: Nat, +r: exec.Read) -> {exec.Exec.cells(Exec.load(e, at, r)) == exec.Exec.cells(e) : Nat}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.heat(e: exec.Exec, +at: Nat, +r: exec.Read) -> {exec.Exec.heat(Exec.load(e, at, r)) == exec.Exec.heat(e) : nanobend.Heat}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.heat_put(e: exec.Exec, -h: nanobend.Heat, +at: Nat, +r: exec.Read) ->
  {exec.Exec.heat.put(Exec.load(e, at, r), h) == Exec.load(exec.Exec.heat.put(e, h), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.left(e: exec.Exec, -w: Nat, +at: Nat, +r: exec.Read) ->
  {exec.Exec.left(Exec.load(e, at, r), w) == Exec.load(exec.Exec.left(e, w), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.born(e: exec.Exec, -m: Nat, +at: Nat, +r: exec.Read) ->
  {exec.Exec.born(Exec.load(e, at, r), m) == Exec.load(exec.Exec.born(e, m), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.give(e: exec.Exec, -v: nanobend.Val, +at: Nat, +r: exec.Read) ->
  {exec.Exec.give(Exec.load(e, at, r), laws.Read.load(v, at, r)) == Exec.load(exec.Exec.give(e, v), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.root(e: exec.Exec, -t: state.Tree, +at: Nat, +r: exec.Read) ->
  {exec.Exec.root(Exec.load(e, at, r), laws.Tree.load_all(t, at, r)) == Exec.load(exec.Exec.root(e, t), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.tree(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.tree(Exec.load(e, at, r)) == laws.Tree.load_all(exec.Exec.tree(e), at, r) : state.Tree}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.book(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.book(Exec.load(e, at, r)) == exec.Exec.book(e) : nanobend.Book}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.call_end(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.call.end(Exec.load(e, at, r)) == Exec.load(exec.Exec.call.end(e), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.defn_put(e: exec.Exec, -b: vm.Vm, -m: Nat, +at: Nat, +r: exec.Read) ->
  {exec.Exec.defn.put(Exec.load(e, at, r), b, m) == Exec.load(exec.Exec.defn.put(e, b, m), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.wait(e: exec.Exec, -w: List<&2, exec.Call>, +at: Nat, +r: exec.Read) ->
  {exec.Exec.wait(Exec.load(e, at, r), Calls.load(w, at, r)) == Exec.load(exec.Exec.wait(e, w), at, r) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.calls(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.calls(Exec.load(e, at, r)) == Calls.load(exec.Exec.calls(e), at, r) : List<&2, exec.Call>}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.gave(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.gave(Exec.load(e, at, r)) == laws.Read.load(exec.Exec.gave(e), at, r) : nanobend.Val}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      {==}

def Load.self(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.self(Exec.load(e, at, r)) == exec.Exec.self(e) : hash.Hash}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case exec.Call{self, from, n, coin, stat} <> w:
          {==}
        case Nil{}:
          {==}

def Comm.pay(e: exec.Exec, +k: Nat, +at: Nat, +r: exec.Read) -> Comm(exec.Exec.pay(e, k), exec.Exec.pay(Exec.load(e, at, r), k), at, r):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      +left = nanobend.Heat.left(heat)
      Comm.pick(Nat.is_le(k, left),
        Done{exec.Exec.left(e, Nat.sub(left, k))}, Fail{exec.Why{"out of work"}},
        Done{exec.Exec.left(Exec.load(e, at, r), Nat.sub(left, k))}, Fail{exec.Why{"out of work"}}, at, r,
        Comm.done(exec.Exec.left(e, Nat.sub(left, k)), exec.Exec.left(Exec.load(e, at, r), Nat.sub(left, k)), at, r, Load.left(e, Nat.sub(left, k), at, r)),
        Comm.why("out of work", at, r))

def Load.hash_val(h: hash.Hash, +k: Nat, +at: Nat, -r: exec.Read) -> {laws.Read.load(vm.Hash.val(h, k), at, r) == vm.Hash.val(h, k) : nanobend.Val}:
  match h:
    case hash.Hash{a, b, x, d}:
      {==}

def Load.data_val(numbs: List<&2, word.U64>, +k: Nat, +at: Nat, -r: exec.Read) -> {laws.Read.load(vm.Data.val(numbs, k), at, r) == vm.Data.val(numbs, k) : nanobend.Val}:
  match numbs:
    case Nil{}:
      {==}
    case n <> +ns:
      +here = Nat.add(k, List.length(&2, word.U64, ns))
      Equal.cong(nanobend.Val, nanobend.Val, v => nanobend.VInj{nanobend.CBare{}, True{}, nanobend.VTup{nanobend.CBorn{here}, nanobend.VNum{n}, v}},
        laws.Read.load(vm.Data.val(ns, k), at, r), vm.Data.val(ns, k), Load.data_val(ns, k, at, r))

def Load.call_arg(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.call.arg(Exec.load(e, at, r)) == laws.Read.load(exec.Exec.call.arg(e), at, r) : nanobend.Val}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case exec.Call{self, +from, n, coin, stat} <> w:
          +k = nanobend.Heat.cells(heat)
          -V = nanobend.Val
          -rest = {vm.Val.pair(4n+k, nanobend.VNum{sent}, vm.Val.pair(3n+k, nanobend.VNum{high}, laws.Read.load(gave, at, r))) : V}
          Equal.cong(V, V, x => vm.Val.pair(6n+k, laws.Read.load(stat, at, r), vm.Val.pair(5n+k, x, rest)),
            vm.Hash.val(from, k), laws.Read.load(vm.Hash.val(from, k), at, r), Equal.sym(V, laws.Read.load(vm.Hash.val(from, k), at, r), vm.Hash.val(from, k), Load.hash_val(from, k, at, r)))
        case Nil{}:
          {==}

def Load.call_code(e: exec.Exec, +at: Nat, +r: exec.Read) ->
  {exec.Exec.call.code(Exec.load(e, at, r)) == exec.Exec.call.code(e) : nanobend.Fun}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case exec.Call{self, from, word.U64{x, y}, coin, stat} <> exec.Call{s2, f2, n2, c2, st2} <> w2:
          {==}
        case exec.Call{self, from, n, coin, stat} <> Nil{}:
          {==}
        case Nil{}:
          {==}

def RanView.isdone(v: laws.RanView) -> Bool:
  match v:
    case laws.RDone{g, h}:
      True{}
    case _:
      False{}

def RanView.isfail(v: laws.RanView) -> Bool:
  match v:
    case laws.RFail{w}:
      True{}
    case _:
      False{}

def RanView.why(v: laws.RanView) -> String:
  match v:
    case laws.RFail{w}:
      w
    case _:
      ""

def RanView.gave(v: laws.RanView) -> nanobend.Val:
  match v:
    case laws.RDone{g, h}:
      g
    case _:
      nanobend.VOne{}

def RanView.heat(v: laws.RanView) -> nanobend.Heat:
  match v:
    case laws.RDone{g, h}:
      h
    case _:
      nanobend.Cold{""}

# A run viewed as done is done, with that value and heat.
def View.done(y: Result<&2, &2, nanobend.Ran, nanobend.Run>, -g: nanobend.Val, -h: nanobend.Heat) -> (
  {laws.Ran.view(y) == laws.RDone{g, h} : laws.RanView} -> {y == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}
):
  match y:
    case Done{nanobend.Run{+a, +b}}:
      e => Equal.twice(laws.RanView, laws.RDone{a, b}, laws.RDone{g, h}, {Done{nanobend.Run{a, b}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}, e)(e1 => e2 =>
        %Equal.sym(nanobend.Val, a, g, Equal.cong(laws.RanView, nanobend.Val, v => RanView.gave(v), laws.RDone{a, b}, laws.RDone{g, h}, e1)) : {Done{nanobend.Run{_, b}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}
        %Equal.sym(nanobend.Heat, b, h, Equal.cong(laws.RanView, nanobend.Heat, v => RanView.heat(v), laws.RDone{a, b}, laws.RDone{g, h}, e2)) : {Done{nanobend.Run{g, _}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}
        {==})
    case Fail{nanobend.Miss{b, t, s, ks, mg, mf}}:
      e => Empty.absurd({Fail{nanobend.Miss{b, t, s, ks, mg, mf}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isdone(v), laws.RMiss{}, laws.RDone{g, h}, e)))
    case Fail{nanobend.End{w}}:
      e => Empty.absurd({Fail{nanobend.End{w}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isdone(v), laws.RFail{w}, laws.RDone{g, h}, e)))
    case Fail{nanobend.Has{v1, h1}}:
      e => Empty.absurd({Fail{nanobend.Has{v1, h1}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isdone(v), laws.RFail{"out of work"}, laws.RDone{g, h}, e)))
    case Fail{nanobend.Tired{s, ks}}:
      e => Empty.absurd({Fail{nanobend.Tired{s, ks}} == Done{nanobend.Run{g, h}} : Result<&2, &2, nanobend.Ran, nanobend.Run>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isdone(v), laws.RFail{"out of work"}, laws.RDone{g, h}, e)))

# A run viewed as a failure in words w: a step fails in those words.
def View.fail(+e: exec.Exec, y: Result<&2, &2, nanobend.Ran, nanobend.Run>, -w: String, -then: exec.Then) -> (
  {laws.Ran.view(y) == laws.RFail{w} : laws.RanView} -> {exec.Exec.run.go(e, y, then) == Fail{exec.Why{w}} : Result<&2, &2, exec.Stop, exec.Exec>}
):
  match y:
    case Done{nanobend.Run{a, b}}:
      q => Empty.absurd({exec.Exec.run.go(e, Done{nanobend.Run{a, b}}, then) == Fail{exec.Why{w}} : Result<&2, &2, exec.Stop, exec.Exec>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isfail(v), laws.RDone{a, b}, laws.RFail{w}, q)))
    case Fail{nanobend.Miss{b, t, s, ks, mg, mf}}:
      q => Empty.absurd({exec.Exec.run.go(e, Fail{nanobend.Miss{b, t, s, ks, mg, mf}}, then) == Fail{exec.Why{w}} : Result<&2, &2, exec.Stop, exec.Exec>}, Bool.clash(Equal.cong(laws.RanView, Bool, v => RanView.isfail(v), laws.RMiss{}, laws.RFail{w}, q)))
    case Fail{nanobend.End{w2}}:
      q => Equal.cong(String, Result<&2, &2, exec.Stop, exec.Exec>, x => Fail{exec.Why{x}}, w2, w, Equal.cong(laws.RanView, String, v => RanView.why(v), laws.RFail{w2}, laws.RFail{w}, q))
    case Fail{nanobend.Has{v1, h1}}:
      q => Equal.cong(String, Result<&2, &2, exec.Stop, exec.Exec>, x => Fail{exec.Why{x}}, "out of work", w, Equal.cong(laws.RanView, String, v => RanView.why(v), laws.RFail{"out of work"}, laws.RFail{w}, q))
    case Fail{nanobend.Tired{s, ks}}:
      q => Equal.cong(String, Result<&2, &2, exec.Stop, exec.Exec>, x => Fail{exec.Why{x}}, "out of work", w, Equal.cong(laws.RanView, String, v => RanView.why(v), laws.RFail{"out of work"}, laws.RFail{w}, q))

# An engine's run in a step, with the cell read in, given the engine's view.
def Comm.run_go(
  +e: exec.Exec, x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +y: Result<&2, &2, nanobend.Ran, nanobend.Run>, -then: exec.Then, +at: Nat, +r: exec.Read,
  hv: {laws.Ran.view(laws.Ran.pick(x, y)) == laws.Ran.view(Ran.loadr(x, at, r)) : laws.RanView}
) -> Comm(exec.Exec.run.go(e, x, then), exec.Exec.run.go(Exec.load(e, at, r), y, then), at, r):
  match x:
    case Done{nanobend.Run{+gave, +heat}}:
      -X = exec.Exec
      %Equal.sym(Result<&2, &2, nanobend.Ran, nanobend.Run>, y, Done{nanobend.Run{laws.Read.load(gave, at, r), heat}}, View.done(y, laws.Read.load(gave, at, r), heat)(hv)) :
        Comm(exec.Exec.run.go(e, Done{nanobend.Run{gave, heat}}, then), exec.Exec.run.go(Exec.load(e, at, r), _, then), at, r)
      Comm.done(exec.Exec.give(exec.Exec.heat.put(e, heat), gave), exec.Exec.give(exec.Exec.heat.put(Exec.load(e, at, r), heat), laws.Read.load(gave, at, r)), at, r,
        Equal.trans(X,
          exec.Exec.give(exec.Exec.heat.put(Exec.load(e, at, r), heat), laws.Read.load(gave, at, r)),
          exec.Exec.give(Exec.load(exec.Exec.heat.put(e, heat), at, r), laws.Read.load(gave, at, r)),
          Exec.load(exec.Exec.give(exec.Exec.heat.put(e, heat), gave), at, r),
          Equal.cong(X, X, q => exec.Exec.give(q, laws.Read.load(gave, at, r)), exec.Exec.heat.put(Exec.load(e, at, r), heat), Exec.load(exec.Exec.heat.put(e, heat), at, r), Load.heat_put(e, heat, at, r)),
          Load.give(exec.Exec.heat.put(e, heat), gave, at, r)))
    case Fail{nanobend.Miss{+b, +t, s, ks, +mg, +mf}}:
      u => Empty.absurd({exec.Exec.run.go(Exec.load(e, at, r), y, then) == Fail{exec.Stall{b, t, nanobend.Miss{b, t, s, ks, mg, mf}, e, then}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{nanobend.End{why}}:
      u => View.fail(Exec.load(e, at, r), y, why, then)(hv)
    case Fail{nanobend.Has{v, hh}}:
      u => View.fail(Exec.load(e, at, r), y, "out of work", then)(hv)
    case Fail{nanobend.Tired{s, ks}}:
      u => View.fail(Exec.load(e, at, r), y, "out of work", then)(hv)

# The engine's run in a step, with the cell read in (given engine_far).
def Comm.run(
  +e: exec.Exec, +f: nanobend.Fun, +arg: nanobend.Val, -then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}
) -> Comm(exec.Exec.run(e, f, arg, then), exec.Exec.run(Exec.load(e, at, r), f, laws.Read.load(arg, at, r), then), at, r):
  +h = exec.Exec.heat(e)
  %Equal.sym(nanobend.Heat, exec.Exec.heat(Exec.load(e, at, r)), exec.Exec.heat(e), Load.heat(e, at, r)) : Comm(exec.Exec.run(e, f, arg, then), exec.Exec.run.go(Exec.load(e, at, r), nanobend.Fun.call(f, laws.Read.load(arg, at, r), _), then), at, r)
  Comm.run_go(e, nanobend.Fun.call(f, arg, h), nanobend.Fun.call(f, laws.Read.load(arg, at, r), h), then, at, r, Eng.at(at, r, eng, f, arg, h))

def Comm.call_go(+e: exec.Exec, -then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.call.go(e, then), exec.Exec.call.go(Exec.load(e, at, r), then), at, r):
  +b = exec.Exec.born(e, exec.CALL_CELLS())
  +f = exec.Exec.call.code(e)
  +a = exec.Exec.call.arg(e)
  -X = exec.Exec
  %Equal.sym(nanobend.Val, exec.Exec.call.arg(Exec.load(e, at, r)), laws.Read.load(a, at, r), Load.call_arg(e, at, r)) :
    Comm(exec.Exec.run(b, f, a, then), exec.Exec.run(exec.Exec.born(Exec.load(e, at, r), exec.CALL_CELLS()), exec.Exec.call.code(Exec.load(e, at, r)), _, then), at, r)
  %Equal.sym(nanobend.Fun, exec.Exec.call.code(Exec.load(e, at, r)), f, Load.call_code(e, at, r)) :
    Comm(exec.Exec.run(b, f, a, then), exec.Exec.run(exec.Exec.born(Exec.load(e, at, r), exec.CALL_CELLS()), _, laws.Read.load(a, at, r), then), at, r)
  %Equal.sym(X, exec.Exec.born(Exec.load(e, at, r), exec.CALL_CELLS()), Exec.load(b, at, r), Load.born(e, exec.CALL_CELLS(), at, r)) :
    Comm(exec.Exec.run(b, f, a, then), exec.Exec.run(_, f, laws.Read.load(a, at, r), then), at, r)
  Comm.run(b, f, a, then, at, r, eng)

def Comm.after_plain(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read, hx: Comm(x, y, at, r)
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, x, e => Done{exec.Exec.call.end(e)}),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, e => Done{exec.Exec.call.end(e)}), at, r
):
  Comm.bind(x, y, e => Done{exec.Exec.call.end(e)}, e => Done{exec.Exec.call.end(e)}, at, r, hx,
    e => Comm.done(exec.Exec.call.end(e), exec.Exec.call.end(Exec.load(e, at, r)), at, r, Load.call_end(e, at, r)))

def Load.made(e: state.Entry, +at: Nat, +r: exec.Read) -> {state.Entry.made(laws.Entry.load(e, at, r)) == state.Entry.made(e) : Nat}:
  match e:
    case state.Cont{coin, main, stat}:
      {==}
    case state.User{key, coin}:
      {==}
    case state.Busy{}:
      {==}

def Met.if_one(below: Bool, -z1: Unit -> Nat, -z2: Unit -> Nat, -o1: Unit -> Nat, -o2: Unit -> Nat, eo: {o1(Unit{}) == o2(Unit{}) : Nat}) ->
  {state.Tree.set.met.if(z1, o1, below, True{}) == state.Tree.set.met.if(z2, o2, below, True{}) : Nat}:
  match below:
    case True{}:
      Equal.cong(Nat, Nat, x => 1n+x, o1(Unit{}), o2(Unit{}), eo)
    case False{}:
      {==}

def Met.if_zero(below: Bool, -z1: Unit -> Nat, -z2: Unit -> Nat, -o1: Unit -> Nat, -o2: Unit -> Nat, ez: {z1(Unit{}) == z2(Unit{}) : Nat}) ->
  {state.Tree.set.met.if(z1, o1, below, False{}) == state.Tree.set.met.if(z2, o2, below, False{}) : Nat}:
  match below:
    case True{}:
      Equal.cong(Nat, Nat, x => 1n+x, z1(Unit{}), z2(Unit{}), ez)
    case False{}:
      {==}

# A set's walk meets as many nodes with a cell read in.
def Load.set_met(t: state.Tree, +split: Nat, +key: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.set.met(laws.Tree.load_all(t, at, r), split, key) == state.Tree.set.met(t, split, key) : Nat}
):
  match t:
    case state.Node{age, +bit, z, o}:
      +below = Nat.is_lt(bit, split)
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {state.Tree.set.met.if(u => state.Tree.set.met(laws.Tree.load_all(z, at, r), split, key), u => state.Tree.set.met(laws.Tree.load_all(o, at, r), split, key), below, c)
            == state.Tree.set.met.if(u => state.Tree.set.met(z, split, key), u => state.Tree.set.met(o, split, key), below, c) : Nat}
        ),
        e => h => Met.if_one(below, u => state.Tree.set.met(laws.Tree.load_all(z, at, r), split, key), u => state.Tree.set.met(z, split, key),
          u => state.Tree.set.met(laws.Tree.load_all(o, at, r), split, key), u => state.Tree.set.met(o, split, key), Load.set_met(o, split, key, at, r)(h)),
        e => h => Met.if_zero(below, u => state.Tree.set.met(laws.Tree.load_all(z, at, r), split, key), u => state.Tree.set.met(z, split, key),
          u => state.Tree.set.met(laws.Tree.load_all(o, at, r), split, key), u => state.Tree.set.met(o, split, key), Load.set_met(z, split, key, at, r)(h))
      )
    case state.Far{b}:
      h => Empty.absurd({state.Tree.set.met(laws.Tree.load_all(state.Far{b}, at, r), split, key) == 0n : Nat}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Leaf{age, a, b}:
      h => {==}
    case state.Void{}:
      h => {==}

# A set's walk reads the same cells with a cell read in.
def Load.set_reads(t: state.Tree, +split: Nat, +key: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.Tree.set.reads(laws.Tree.load_all(t, at, r), split, key) == state.Tree.set.reads(t, split, key) : List<&2, Nat>}
):
  match t:
    case state.Node{age, +bit, z, o}:
      -L = List<&2, Nat>
      +below = Nat.is_lt(bit, split)
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {word.Bool.if(L, below, u => state.Age.reads(age, word.Bool.if(L, c, u => state.Tree.set.reads(laws.Tree.load_all(o, at, r), split, key), u => state.Tree.set.reads(laws.Tree.load_all(z, at, r), split, key))), u => Nil{})
            == word.Bool.if(L, below, u => state.Age.reads(age, word.Bool.if(L, c, u => state.Tree.set.reads(o, split, key), u => state.Tree.set.reads(z, split, key))), u => Nil{}) : L}
        ),
        e => h => Equal.cong(L, L, x => word.Bool.if(L, below, u => state.Age.reads(age, x), u => Nil{}),
          state.Tree.set.reads(laws.Tree.load_all(o, at, r), split, key), state.Tree.set.reads(o, split, key), Load.set_reads(o, split, key, at, r)(h)),
        e => h => Equal.cong(L, L, x => word.Bool.if(L, below, u => state.Age.reads(age, x), u => Nil{}),
          state.Tree.set.reads(laws.Tree.load_all(z, at, r), split, key), state.Tree.set.reads(z, split, key), Load.set_reads(z, split, key, at, r)(h))
      )
    case state.Far{b}:
      h => Empty.absurd({state.Tree.set.reads(laws.Tree.load_all(state.Far{b}, at, r), split, key) == Nil{} : List<&2, Nat>}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Leaf{state.Old{a}, x, b}:
      h => {==}
    case state.Leaf{state.New{}, x, b}:
      h => {==}
    case state.Void{}:
      h => {==}

def Load.keys(t: state.Tree, +key: hash.Hash, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(t, key) == None{} : Maybe<&2, Nat>} ->
  {state.State.set.keys(state.Tree.near(laws.Tree.load_all(t, at, r), key), addr) == state.State.set.keys(state.Tree.near(t, key), addr) : Nat}
):
  match t:
    case state.Far{b}:
      h => Empty.absurd({state.State.set.keys(state.Tree.near(laws.Tree.load_all(state.Far{b}, at, r), key), addr) == 1n : Nat}, Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{b}, Equal.sym(Maybe<&2, Nat>, Some{b}, None{}, h))))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == None{} : Maybe<&2, Nat>} ->
          {state.State.set.keys(word.Bool.if(state.Tree, c, u => state.Tree.near(laws.Tree.load_all(o, at, r), key), u => state.Tree.near(laws.Tree.load_all(z, at, r), key)), addr)
            == state.State.set.keys(word.Bool.if(state.Tree, c, u => state.Tree.near(o, key), u => state.Tree.near(z, key)), addr) : Nat}
        ),
        e => Load.keys(o, key, addr, at, r),
        e => Load.keys(z, key, addr, at, r)
      )
    case state.Leaf{age, a, body}:
      h => {==}
    case state.Void{}:
      h => {==}

def Comm.walk_end(+e: exec.Exec, +more: Nat, t: nanobend.Toll, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.walk.end(e, more, t), exec.Exec.walk.end(Exec.load(e, at, r), more, t), at, r):
  match t:
    case nanobend.Toll{+work, +seen}:
      -X = exec.Exec
      +h = exec.Exec.heat(e)
      +e1 = exec.Exec.heat.put(e, nanobend.Heat.seen.put(h, seen))
      %Equal.sym(nanobend.Heat, exec.Exec.heat(Exec.load(e, at, r)), h, Load.heat(e, at, r)) :
        Comm(exec.Exec.pay(e1, Nat.add(work, more)), exec.Exec.pay(exec.Exec.heat.put(Exec.load(e, at, r), nanobend.Heat.seen.put(_, seen)), Nat.add(work, more)), at, r)
      %Equal.sym(X, exec.Exec.heat.put(Exec.load(e, at, r), nanobend.Heat.seen.put(h, seen)), Exec.load(e1, at, r), Load.heat_put(e, nanobend.Heat.seen.put(h, seen), at, r)) :
        Comm(exec.Exec.pay(e1, Nat.add(work, more)), exec.Exec.pay(_, Nat.add(work, more)), at, r)
      Comm.pay(e1, Nat.add(work, more), at, r)

# A walk's pay, with a cell read in (the heat is the same).
def Comm.walk(+e: exec.Exec, +more: Nat, +reads: List<&2, Nat>, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.walk(e, more, reads), exec.Exec.walk(Exec.load(e, at, r), more, reads), at, r):
  +h = exec.Exec.heat(e)
  %Equal.sym(nanobend.Heat, exec.Exec.heat(Exec.load(e, at, r)), h, Load.heat(e, at, r)) :
    Comm(exec.Exec.walk(e, more, reads), exec.Exec.walk.end(Exec.load(e, at, r), more, nanobend.Seen.reads(reads, nanobend.Heat.seen(_), 0n)), at, r)
  Comm.walk_end(e, more, nanobend.Seen.reads(reads, nanobend.Heat.seen(h), 0n), at, r)

def Comm.near_if(
  +key: hash.Hash, w: Maybe<&2, Nat>, -w2: Maybe<&2, Nat>, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  ew: {w == None{} : Maybe<&2, Nat>} -> {w2 == None{} : Maybe<&2, Nat>},
  hg: {w == None{} : Maybe<&2, Nat>} -> Comm(go(Unit{}), go2(Unit{}), at, r)
) -> Comm(exec.Exec.near.if(key, w, go), exec.Exec.near.if(key, w2, go2), at, r):
  match w:
    case None{}:
      %Equal.sym(Maybe<&2, Nat>, w2, None{}, ew({==})) : Comm(go(Unit{}), exec.Exec.near.if(key, _, go2), at, r)
      hg({==})
    case Some{+b}:
      u => Empty.absurd({exec.Exec.near.if(key, w2, go2) == Fail{exec.Want{b, key}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)

# A read of the entry at addr, with a cell read in.
def Comm.get(+e: exec.Exec, +addr: hash.Hash, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.get(e, addr), exec.Exec.get(Exec.load(e, at, r), addr), at, r):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(addr)
  -T = state.Tree
  -M = Maybe<&2, Nat>
  %Equal.sym(T, exec.Exec.tree(Exec.load(e, at, r)), laws.Tree.load_all(root, at, r), Load.tree(e, at, r)) :
    Comm(exec.Exec.get(e, addr),
      exec.Exec.near.if(key, state.Tree.wants(_, key), u => exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(_, addr), 1n), state.State.get.reads(_, addr))), at, r)
  Comm.near_if(key, state.Tree.wants(root, key), state.Tree.wants(laws.Tree.load_all(root, at, r), key),
    u => exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
    u => exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(laws.Tree.load_all(root, at, r), addr), 1n), state.State.get.reads(laws.Tree.load_all(root, at, r), addr)),
    at, r,
    Load.wants(root, key, at, r),
    h => Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
        exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(laws.Tree.load_all(root, at, r), addr), 1n), state.State.get.reads(laws.Tree.load_all(root, at, r), addr)), at, r), h)(h1 => h2 =>
      %Equal.sym(Nat, state.State.get.met(laws.Tree.load_all(root, at, r), addr), state.State.get.met(root, addr), Load.met(root, key, at, r)(h1)) :
        Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
          exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(_, 1n), state.State.get.reads(laws.Tree.load_all(root, at, r), addr)), at, r)
      %Equal.sym(List<&2, Nat>, state.State.get.reads(laws.Tree.load_all(root, at, r), addr), state.State.get.reads(root, addr), Load.reads(root, key, addr, True{}, at, r)(h2)) :
        Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
          exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(root, addr), 1n), _), at, r)
      Comm.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr), at, r)))

def Load.set_reads_all(+root: state.Tree, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} ->
  {state.State.set.reads(laws.Tree.load_all(root, at, r), addr) == state.State.set.reads(root, addr) : List<&2, Nat>}
):
  +key = state.Hash.key(addr)
  -L = List<&2, Nat>
  -M = Maybe<&2, Nat>
  +s0 = state.State.set.go(state.Tree.near(root, key), addr, key)
  h => Equal.twice(M, state.Tree.wants(root, key), None{}, {state.State.set.reads(laws.Tree.load_all(root, at, r), addr) == state.State.set.reads(root, addr) : L}, h)(h1 => h23 =>
    Equal.twice(M, state.Tree.wants(root, key), None{}, {state.State.set.reads(laws.Tree.load_all(root, at, r), addr) == state.State.set.reads(root, addr) : L}, h23)(h2 => h3 =>
      %Equal.sym(Nat, state.State.set.go(state.Tree.near(laws.Tree.load_all(root, at, r), key), addr, key), s0, Load.split(root, key, addr, at, r)(h1)) :
        {state.Nats.append(state.Tree.near.reads(laws.Tree.load_all(root, at, r), key, addr, False{}), state.Tree.set.reads(laws.Tree.load_all(root, at, r), _, key)) == state.State.set.reads(root, addr) : L}
      %Equal.sym(L, state.Tree.near.reads(laws.Tree.load_all(root, at, r), key, addr, False{}), state.Tree.near.reads(root, key, addr, False{}), Load.reads(root, key, addr, False{}, at, r)(h2)) :
        {state.Nats.append(_, state.Tree.set.reads(laws.Tree.load_all(root, at, r), s0, key)) == state.State.set.reads(root, addr) : L}
      %Equal.sym(L, state.Tree.set.reads(laws.Tree.load_all(root, at, r), s0, key), state.Tree.set.reads(root, s0, key), Load.set_reads(root, s0, key, at, r)(h3)) :
        {state.Nats.append(state.Tree.near.reads(root, key, addr, False{}), _) == state.State.set.reads(root, addr) : L}
      {==}))

def Load.set_met_all(+root: state.Tree, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} ->
  {state.State.set.met(laws.Tree.load_all(root, at, r), addr) == state.State.set.met(root, addr) : Nat}
):
  +key = state.Hash.key(addr)
  -M = Maybe<&2, Nat>
  +s0 = state.State.set.go(state.Tree.near(root, key), addr, key)
  h => Equal.twice(M, state.Tree.wants(root, key), None{}, {state.State.set.met(laws.Tree.load_all(root, at, r), addr) == state.State.set.met(root, addr) : Nat}, h)(h1 => h23 =>
    Equal.twice(M, state.Tree.wants(root, key), None{}, {state.State.set.met(laws.Tree.load_all(root, at, r), addr) == state.State.set.met(root, addr) : Nat}, h23)(h2 => h3 =>
      %Equal.sym(Nat, state.State.set.go(state.Tree.near(laws.Tree.load_all(root, at, r), key), addr, key), s0, Load.split(root, key, addr, at, r)(h1)) :
        {Nat.add(state.Tree.near.met(laws.Tree.load_all(root, at, r), key), state.Tree.set.met(laws.Tree.load_all(root, at, r), _, key)) == state.State.set.met(root, addr) : Nat}
      %Equal.sym(Nat, state.Tree.near.met(laws.Tree.load_all(root, at, r), key), state.Tree.near.met(root, key), Load.met(root, key, at, r)(h2)) :
        {Nat.add(_, state.Tree.set.met(laws.Tree.load_all(root, at, r), s0, key)) == state.State.set.met(root, addr) : Nat}
      %Equal.sym(Nat, state.Tree.set.met(laws.Tree.load_all(root, at, r), s0, key), state.Tree.set.met(root, s0, key), Load.set_met(root, s0, key, at, r)(h3)) :
        {Nat.add(state.Tree.near.met(root, key), _) == state.State.set.met(root, addr) : Nat}
      {==}))

def Load.set_cells(+root: state.Tree, +addr: hash.Hash, +e: state.Entry, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(root, state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} ->
  {state.State.set.cells(laws.Tree.load_all(root, at, r), addr, laws.Entry.load(e, at, r)) == state.State.set.cells(root, addr, e) : Nat}
):
  +key = state.Hash.key(addr)
  -M = Maybe<&2, Nat>
  +s0 = state.State.set.go(state.Tree.near(root, key), addr, key)
  h => Equal.twice(M, state.Tree.wants(root, key), None{}, {state.State.set.cells(laws.Tree.load_all(root, at, r), addr, laws.Entry.load(e, at, r)) == state.State.set.cells(root, addr, e) : Nat}, h)(h1 => h2 =>
    %Equal.sym(Nat, state.State.set.go(state.Tree.near(laws.Tree.load_all(root, at, r), key), addr, key), s0, Load.split(root, key, addr, at, r)(h1)) :
      {Nat.add(state.Entry.made(laws.Entry.load(e, at, r)), 4n+Nat.add(state.Tree.set.met(laws.Tree.load_all(root, at, r), _, key), Bool.pick(Nat, Nat.is_eq(_, 256n), 0n, 1n))) == state.State.set.cells(root, addr, e) : Nat}
    %Equal.sym(Nat, state.Tree.set.met(laws.Tree.load_all(root, at, r), s0, key), state.Tree.set.met(root, s0, key), Load.set_met(root, s0, key, at, r)(h2)) :
      {Nat.add(state.Entry.made(laws.Entry.load(e, at, r)), 4n+Nat.add(_, Bool.pick(Nat, Nat.is_eq(s0, 256n), 0n, 1n))) == state.State.set.cells(root, addr, e) : Nat}
    %Equal.sym(Nat, state.Entry.made(laws.Entry.load(e, at, r)), state.Entry.made(e), Load.made(e, at, r)) :
      {Nat.add(_, 4n+Nat.add(state.Tree.set.met(root, s0, key), Bool.pick(Nat, Nat.is_eq(s0, 256n), 0n, 1n))) == state.State.set.cells(root, addr, e) : Nat}
    {==})

def Comm.put_k(
  +x: exec.Exec, +cells: Nat, -cells2: Nat, -set: state.Tree, -set2: state.Tree, +at: Nat, +r: exec.Read,
  hc: {cells2 == cells : Nat}, hs: {set2 == laws.Tree.load_all(set, at, r) : state.Tree}
) -> Comm(Done{exec.Exec.root(exec.Exec.born(x, cells), set)}, Done{exec.Exec.root(exec.Exec.born(Exec.load(x, at, r), cells2), set2)}, at, r):
  -X = exec.Exec
  %Equal.sym(Nat, cells2, cells, hc) :
    Comm(Done{exec.Exec.root(exec.Exec.born(x, cells), set)}, Done{exec.Exec.root(exec.Exec.born(Exec.load(x, at, r), _), set2)}, at, r)
  %Equal.sym(state.Tree, set2, laws.Tree.load_all(set, at, r), hs) :
    Comm(Done{exec.Exec.root(exec.Exec.born(x, cells), set)}, Done{exec.Exec.root(exec.Exec.born(Exec.load(x, at, r), cells), _)}, at, r)
  %Equal.sym(X, exec.Exec.born(Exec.load(x, at, r), cells), Exec.load(exec.Exec.born(x, cells), at, r), Load.born(x, cells, at, r)) :
    Comm(Done{exec.Exec.root(exec.Exec.born(x, cells), set)}, Done{exec.Exec.root(_, laws.Tree.load_all(set, at, r))}, at, r)
  Comm.done(exec.Exec.root(exec.Exec.born(x, cells), set), exec.Exec.root(Exec.load(exec.Exec.born(x, cells), at, r), laws.Tree.load_all(set, at, r)), at, r,
    Load.root(exec.Exec.born(x, cells), set, at, r))

# A put of an entry at addr, with a cell read in (the entry with it read in).
def Comm.put(+e: exec.Exec, +addr: hash.Hash, +entry: state.Entry, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.put(e, addr, entry), exec.Exec.put(Exec.load(e, at, r), addr, laws.Entry.load(entry, at, r)), at, r):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(addr)
  +lr = laws.Tree.load_all(root, at, r)
  +le = laws.Entry.load(entry, at, r)
  -T = state.Tree
  -M = Maybe<&2, Nat>
  -X = exec.Exec
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +more = exec.Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  +reads = state.State.set.reads(root, addr)
  +cells = state.State.set.cells(root, addr, entry)
  +set = state.State.set(root, addr, entry)
  -k = {x => Done{exec.Exec.root(exec.Exec.born(x, cells), set)} : X -> R}
  -k2 = {x => Done{exec.Exec.root(exec.Exec.born(x, state.State.set.cells(lr, addr, le)), state.State.set(lr, addr, le))} : X -> R}
  %Equal.sym(T, exec.Exec.tree(Exec.load(e, at, r)), lr, Load.tree(e, at, r)) :
    Comm(exec.Exec.put(e, addr, entry),
      exec.Exec.near.if(key, state.Tree.wants(_, key), u => Result.bind(&2, &2, exec.Stop, X, X,
        exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(_, addr), state.State.set.hashed(_, addr)), state.State.set.reads(_, addr)),
        x => Done{exec.Exec.root(exec.Exec.born(x, state.State.set.cells(_, addr, le)), state.State.set(_, addr, le))})), at, r)
  Comm.near_if(key, state.Tree.wants(root, key), state.Tree.wants(lr, key),
    u => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
    u => Result.bind(&2, &2, exec.Stop, X, X,
      exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), state.State.set.hashed(lr, addr)), state.State.set.reads(lr, addr)), k2),
    at, r,
    Load.wants(root, key, at, r),
    h => Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), state.State.set.hashed(lr, addr)), state.State.set.reads(lr, addr)), k2), at, r), h)(h1 => h2345 =>
      Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), state.State.set.hashed(lr, addr)), state.State.set.reads(lr, addr)), k2), at, r), h2345)(h2 => h345 =>
      Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), state.State.set.hashed(lr, addr)), state.State.set.reads(lr, addr)), k2), at, r), h345)(h3 => h45 =>
      Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), state.State.set.hashed(lr, addr)), state.State.set.reads(lr, addr)), k2), at, r), h45)(h4 => h5 =>
        %Equal.sym(Nat, state.State.set.hashed(lr, addr), state.State.set.hashed(root, addr), Load.keys(root, key, addr, at, r)(h1)) :
          Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.set.met(lr, addr), _), state.State.set.reads(lr, addr)), k2), at, r)
        %Equal.sym(Nat, state.State.set.met(lr, addr), state.State.set.met(root, addr), Load.set_met_all(root, addr, at, r)(h2)) :
          Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(_, state.State.set.hashed(root, addr)), state.State.set.reads(lr, addr)), k2), at, r)
        %Equal.sym(List<&2, Nat>, state.State.set.reads(lr, addr), reads, Load.set_reads_all(root, addr, at, r)(h3)) :
          Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads), k),
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(Exec.load(e, at, r), more, _), k2), at, r)
        Comm.bind(exec.Exec.walk(e, more, reads), exec.Exec.walk(Exec.load(e, at, r), more, reads), k, k2, at, r,
          Comm.walk(e, more, reads, at, r),
          x => Comm.put_k(x, cells, state.State.set.cells(lr, addr, le), set, state.State.set(lr, addr, le), at, r,
            Load.set_cells(root, addr, entry, at, r)(h4), Load.set(root, addr, entry, at, r)(h5))))))))

# Values
# ------

def Load.numb_top(c: nanobend.Val) -> ({laws.Val.top_kept(c) == True{} : Bool} -> {nanobend.Val.numb(c) == word.U64.zero() : word.U64}):
  match c:
    case nanobend.VNum{x}:
      h => Empty.absurd({nanobend.Val.numb(nanobend.VNum{x}) == word.U64.zero() : word.U64}, Bool.clash(h))
    case nanobend.VTup{x, a, b}:
      h => {==}
    case nanobend.VInj{x, s, a}:
      h => {==}
    case nanobend.VRow{n, bits, a}:
      h => {==}
    case nanobend.VFar{a, t}:
      h => {==}
    case nanobend.VOne{}:
      h => {==}

def Load.far_numb(r: exec.Read, +at: Nat, +b: Nat, t: U32, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  {nanobend.Val.numb(laws.Read.far(r, at, b, t)) == word.U64.zero() : word.U64}:
  match r:
    case exec.ReadVal{+c}:
      Bool.case(
        Nat.is_eq(at, b),
        q => {nanobend.Val.numb(Bool.pick(nanobend.Val, q, c, nanobend.VFar{b, t})) == word.U64.zero() : word.U64},
        e => Load.numb_top(c)(hc),
        e => {==}
      )
    case exec.ReadMap{n}:
      {==}

# A number read with a cell read in is the same (a cell is never a number).
def Load.numb(v: nanobend.Val, +at: Nat, +r: exec.Read, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  {nanobend.Val.numb(laws.Read.load(v, at, r)) == nanobend.Val.numb(v) : word.U64}:
  match v:
    case nanobend.VFar{+b, t}:
      Load.far_numb(r, at, b, t, hc)
    case nanobend.VNum{x}:
      {==}
    case nanobend.VTup{x, a, b}:
      {==}
    case nanobend.VInj{x, s, a}:
      {==}
    case nanobend.VRow{n, bits, a}:
      {==}
    case nanobend.VOne{}:
      {==}

# What Val.near gives: all in memory, or Lack.
def Near.ok(x: Result<&2, &2, exec.Stop, Unit>) -> Type:
  match x:
    case Done{u}:
      Unit
    case Fail{exec.Lack{a, t}}:
      Unit
    case Fail{s}:
      Empty

def Near.bind_ok(x: Result<&2, &2, exec.Stop, Unit>, -k: Unit -> Result<&2, &2, exec.Stop, Unit>, hx: Near.ok(x), hk: Near.ok(k(Unit{}))) ->
  Near.ok(Result.bind(&2, &2, exec.Stop, Unit, Unit, x, k)):
  match x:
    case Done{u}:
      match u:
        case Unit{}:
          hk
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Why{w}}:
      hx
    case Fail{exec.Want{a, k1}}:
      hx
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      hx
    case Fail{exec.Hold{a, w, tu}}:
      hx
    case Fail{exec.Wants{a, k1}}:
      hx

def Near.shape(v: nanobend.Val) -> Near.ok(exec.Val.near(v)):
  match v:
    case nanobend.VFar{a, t}:
      Unit{}
    case nanobend.VTup{x, +a, +b}:
      Near.bind_ok(exec.Val.near(a), u => exec.Val.near(b), Near.shape(a), Near.shape(b))
    case nanobend.VInj{x, s, a}:
      Near.shape(a)
    case nanobend.VRow{n, bits, a}:
      Near.shape(a)
    case nanobend.VNum{x}:
      Unit{}
    case nanobend.VOne{}:
      Unit{}

def Res.isdone(x: Result<&2, &2, exec.Stop, Unit>) -> Bool:
  match x:
    case Done{u}:
      True{}
    case Fail{s}:
      False{}

def Near.split(x: Result<&2, &2, exec.Stop, Unit>, -k: Unit -> Result<&2, &2, exec.Stop, Unit>, -P: Type) -> (
  {Result.bind(&2, &2, exec.Stop, Unit, Unit, x, k) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} ->
  ({x == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> {k(Unit{}) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> P) -> P
):
  match x:
    case Done{u}:
      match u:
        case Unit{}:
          h => f => f({==})(h)
    case Fail{s}:
      h => f => Empty.absurd(P, Bool.clash(Equal.cong(Result<&2, &2, exec.Stop, Unit>, Bool, y => Res.isdone(y), Fail{s}, Done{Unit{}}, h)))

# A value all in memory has no cell to read in.
def Load.no_far(v: nanobend.Val, +at: Nat, -r: exec.Read) -> (
  {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> {laws.Read.load(v, at, r) == v : nanobend.Val}
):
  match v:
    case nanobend.VFar{b, t}:
      h => Empty.absurd({laws.Read.load(nanobend.VFar{b, t}, at, r) == nanobend.VFar{b, t} : nanobend.Val},
        Bool.clash(Equal.cong(Result<&2, &2, exec.Stop, Unit>, Bool, y => Res.isdone(y), Fail{exec.Lack{b, t}}, Done{Unit{}}, h)))
    case nanobend.VTup{+x, +a, +b}:
      h => Near.split(exec.Val.near(a), u => exec.Val.near(b), {laws.Read.load(nanobend.VTup{x, a, b}, at, r) == nanobend.VTup{x, a, b} : nanobend.Val})(h)(ha => hb =>
        %Equal.sym(nanobend.Val, laws.Read.load(a, at, r), a, Load.no_far(a, at, r)(ha)) : {nanobend.VTup{x, _, laws.Read.load(b, at, r)} == nanobend.VTup{x, a, b} : nanobend.Val}
        %Equal.sym(nanobend.Val, laws.Read.load(b, at, r), b, Load.no_far(b, at, r)(hb)) : {nanobend.VTup{x, a, _} == nanobend.VTup{x, a, b} : nanobend.Val}
        {==})
    case nanobend.VInj{+x, +s, +a}:
      h => Equal.cong(nanobend.Val, nanobend.Val, y => nanobend.VInj{x, s, y}, laws.Read.load(a, at, r), a, Load.no_far(a, at, r)(h))
    case nanobend.VRow{+n, +bits, +a}:
      h => Equal.cong(nanobend.Val, nanobend.Val, y => nanobend.VRow{n, bits, y}, laws.Read.load(a, at, r), a, Load.no_far(a, at, r)(h))
    case nanobend.VNum{x}:
      h => {==}
    case nanobend.VOne{}:
      h => {==}

def Comm.vnear_done(
  +v: nanobend.Val, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  e1: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>},
  e2: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>},
  e3: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>},
  hg: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> Comm(go(Unit{}), go2(Unit{}), at, r)
) -> Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r):
  %Equal.sym(nanobend.Val, laws.Read.load(v, at, r), v, Load.no_far(v, at, r)(e1)) :
    Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(_), go2), at, r)
  %Equal.sym(Result<&2, &2, exec.Stop, Unit>, exec.Val.near(v), Done{Unit{}}, e2) :
    Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, _, go2), at, r)
  hg(e3)

def Comm.vnear_eq(
  +v: nanobend.Val, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  eq: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>},
  hg: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> Comm(go(Unit{}), go2(Unit{}), at, r)
) -> Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r):
  -RU = Result<&2, &2, exec.Stop, Unit>
  Equal.twice(RU, exec.Val.near(v), Done{Unit{}}, Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r), eq)(e1 => e23 => Equal.twice(RU, exec.Val.near(v), Done{Unit{}}, Comm(go(Unit{}), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r), e23)(e2 => e3 =>
    Comm.vnear_done(v, go, go2, at, r, e1, e2, e3, hg)))

def Comm.vnear_go(
  +v: nanobend.Val, w: Result<&2, &2, exec.Stop, Unit>, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  eq: {exec.Val.near(v) == w : Result<&2, &2, exec.Stop, Unit>}, hok: Near.ok(w),
  hg: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> Comm(go(Unit{}), go2(Unit{}), at, r)
) -> Comm(Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, w, go), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r):
  match w:
    case Done{Unit{}}:
      Comm.vnear_eq(v, go, go2, at, r, eq, hg)
    case Fail{exec.Lack{a, t}}:
      x => Empty.absurd({Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2) == Fail{exec.Lack{a, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, x)
    case Fail{exec.Why{s}}:
      Empty.absurd(Comm(Fail{exec.Why{s}}, Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r), hok)
    case Fail{exec.Want{a, k1}}:
      x => Empty.absurd({Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2) == Fail{exec.Want{a, k1}} : Result<&2, &2, exec.Stop, exec.Exec>}, x)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      x => Empty.absurd({Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2) == Fail{exec.Stall{a, t, ran, e1, th}} : Result<&2, &2, exec.Stop, exec.Exec>}, x)
    case Fail{exec.Hold{a, w2, tu}}:
      x => Empty.absurd({Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2) == Fail{exec.Hold{a, w2, tu}} : Result<&2, &2, exec.Stop, exec.Exec>}, x)
    case Fail{exec.Wants{a, k1}}:
      x => Empty.absurd({Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2) == Fail{exec.Wants{a, k1}} : Result<&2, &2, exec.Stop, exec.Exec>}, x)

# A step that first asks a value all in memory, with a cell read in.
def Comm.vnear(
  +v: nanobend.Val, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read,
  hg: {exec.Val.near(v) == Done{Unit{}} : Result<&2, &2, exec.Stop, Unit>} -> Comm(go(Unit{}), go2(Unit{}), at, r)
) -> Comm(Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(v), go), Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(v, at, r)), go2), at, r):
  Comm.vnear_go(v, exec.Val.near(v), go, go2, at, r, {==}, Near.shape(v), hg)

def Comm.pay_many(+e: exec.Exec, +price: Nat, +many: Nat, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.pay.many(e, price, many), exec.Exec.pay.many(Exec.load(e, at, r), price, many), at, r):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  %Equal.sym(Nat, exec.Exec.work(Exec.load(e, at, r)), exec.Exec.work(e), Load.work(e, at, r)) :
    Comm(exec.Exec.pay.many(e, price, many),
      word.Bool.if(R, Nat.is_le(many, Nat.div(_, price)), u => exec.Exec.pay(Exec.load(e, at, r), Nat.mul(many, price)), u => Fail{exec.Why{"out of work"}}), at, r)
  Comm.if(Nat.is_le(many, Nat.div(exec.Exec.work(e), price)),
    u => exec.Exec.pay(e, Nat.mul(many, price)), u => Fail{exec.Why{"out of work"}},
    u => exec.Exec.pay(Exec.load(e, at, r), Nat.mul(many, price)), u => Fail{exec.Why{"out of work"}}, at, r,
    Comm.pay(e, Nat.mul(many, price), at, r), Comm.why("out of work", at, r))

def Load.answer(+e: exec.Exec, +numbs: List<&2, word.U64>, +at: Nat, +r: exec.Read) ->
  {exec.Exec.answer(Exec.load(e, at, r), numbs) == Exec.load(exec.Exec.answer(e, numbs), at, r) : exec.Exec}:
  -X = exec.Exec
  -V = nanobend.Val
  +n = List.length(&2, word.U64, numbs)
  +k = exec.Exec.cells(e)
  %Equal.sym(Nat, exec.Exec.cells(Exec.load(e, at, r)), k, Load.cells(e, at, r)) :
    {exec.Exec.give(exec.Exec.born(Exec.load(e, at, r), n), vm.Data.val(numbs, _)) == Exec.load(exec.Exec.answer(e, numbs), at, r) : X}
  %Equal.sym(X, exec.Exec.born(Exec.load(e, at, r), n), Exec.load(exec.Exec.born(e, n), at, r), Load.born(e, n, at, r)) :
    {exec.Exec.give(_, vm.Data.val(numbs, k)) == Exec.load(exec.Exec.answer(e, numbs), at, r) : X}
  %Load.data_val(numbs, k, at, r) :
    {exec.Exec.give(Exec.load(exec.Exec.born(e, n), at, r), _) == Exec.load(exec.Exec.answer(e, numbs), at, r) : X}
  Load.give(exec.Exec.born(e, n), vm.Data.val(numbs, k), at, r)

def Comm.answer(+e: exec.Exec, +numbs: List<&2, word.U64>, +at: Nat, +r: exec.Read) ->
  Comm(Done{exec.Exec.answer(e, numbs)}, Done{exec.Exec.answer(Exec.load(e, at, r), numbs)}, at, r):
  Comm.done(exec.Exec.answer(e, numbs), exec.Exec.answer(Exec.load(e, at, r), numbs), at, r, Load.answer(e, numbs, at, r))

def Comm.hash_near(+e: exec.Exec, +data: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.hash.near(e, data), exec.Exec.hash.near(Exec.load(e, at, r), data), at, r):
  +numbs = exec.Data.numbs(data)
  +many = List.length(&2, word.U64, numbs)
  +h = hash.Hash.of(exec.Data.bytes(numbs, bytes.BNil{}))
  Comm.bind(exec.Exec.pay.many(e, exec.WORK_HASH(), many), exec.Exec.pay.many(Exec.load(e, at, r), exec.WORK_HASH(), many),
    x => Done{exec.Exec.answer(x, exec.Hash.numbs(h))}, x => Done{exec.Exec.answer(x, exec.Hash.numbs(h))}, at, r,
    Comm.pay_many(e, exec.WORK_HASH(), many, at, r),
    x => Comm.answer(x, exec.Hash.numbs(h), at, r))

def Comm.hash(+e: exec.Exec, +data: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.hash(e, data), exec.Exec.hash(Exec.load(e, at, r), laws.Read.load(data, at, r)), at, r):
  Comm.vnear(data, u => exec.Exec.hash.near(e, data), u => exec.Exec.hash.near(Exec.load(e, at, r), laws.Read.load(data, at, r)), at, r,
    h =>
      %Equal.sym(nanobend.Val, laws.Read.load(data, at, r), data, Load.no_far(data, at, r)(h)) :
        Comm(exec.Exec.hash.near(e, data), exec.Exec.hash.near(Exec.load(e, at, r), _), at, r)
      Comm.hash_near(e, data, at, r))

def Comm.defn_end(+e: exec.Exec, +many: Nat, kept: Result<&2, &2, String, vm.Vm>, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.defn.end(e, many, kept), exec.Exec.defn.end(Exec.load(e, at, r), many, kept), at, r):
  match kept:
    case Fail{why}:
      Comm.why(String.append("Defn: ", why), at, r)
    case Done{+book}:
      -X = exec.Exec
      +was = exec.Exec.book(e)
      +more = vm.Defn.cells(many, was, vm.Vm.book(book))
      +from = word.U64.from_u32(nanobend.Book.size(was))
      %Equal.sym(nanobend.Book, exec.Exec.book(Exec.load(e, at, r)), was, Load.book(e, at, r)) :
        Comm(Done{exec.Exec.answer(exec.Exec.defn.put(e, book, more), [from])},
          Done{exec.Exec.answer(exec.Exec.defn.put(Exec.load(e, at, r), book, vm.Defn.cells(many, _, vm.Vm.book(book))), [word.U64.from_u32(nanobend.Book.size(_))])}, at, r)
      %Equal.sym(X, exec.Exec.defn.put(Exec.load(e, at, r), book, more), Exec.load(exec.Exec.defn.put(e, book, more), at, r), Load.defn_put(e, book, more, at, r)) :
        Comm(Done{exec.Exec.answer(exec.Exec.defn.put(e, book, more), [from])}, Done{exec.Exec.answer(_, [from])}, at, r)
      Comm.answer(exec.Exec.defn.put(e, book, more), [from], at, r)

def Comm.defn_go(+e: exec.Exec, +numbs: List<&2, word.U64>, +many: Nat, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.defn.go(e, numbs, many), exec.Exec.defn.go(Exec.load(e, at, r), numbs, many), at, r):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      +text = exec.Bytes.text(exec.Data.bytes(numbs, bytes.BNil{}))
      Comm.defn_end(exec.Exec{book, root, high, heat, code, wait, main, gave, sent}, many, vm.Vm.keep(book, text), at, r)

def Comm.defn_k(+x: exec.Exec, +numbs: List<&2, word.U64>, +many: Nat, +each: Nat, +at: Nat, +r: exec.Read) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many)),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay.many(Exec.load(x, at, r), each, many), y => exec.Exec.defn.go(y, numbs, many)), at, r):
  Comm.bind(exec.Exec.pay.many(x, each, many), exec.Exec.pay.many(Exec.load(x, at, r), each, many),
    y => exec.Exec.defn.go(y, numbs, many), y => exec.Exec.defn.go(y, numbs, many), at, r,
    Comm.pay_many(x, each, many, at, r),
    y => Comm.defn_go(y, numbs, many, at, r))

def Comm.defn_near(+e: exec.Exec, +code: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.defn.near(e, code), exec.Exec.defn.near(Exec.load(e, at, r), code), at, r):
  +numbs = exec.Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  +each = Nat.mul(8n, nanobend.REACH_BYTE())
  -X = exec.Exec
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  Comm.bind(exec.Exec.pay(e, nanobend.REACH_WORK()), exec.Exec.pay(Exec.load(e, at, r), nanobend.REACH_WORK()),
    x => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many)),
    x => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many)), at, r,
    Comm.pay(e, nanobend.REACH_WORK(), at, r),
    x => Comm.defn_k(x, numbs, many, each, at, r))

def Comm.defn(+e: exec.Exec, +code: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.defn(e, code), exec.Exec.defn(Exec.load(e, at, r), laws.Read.load(code, at, r)), at, r):
  Comm.vnear(code, u => exec.Exec.defn.near(e, code), u => exec.Exec.defn.near(Exec.load(e, at, r), laws.Read.load(code, at, r)), at, r,
    h =>
      %Equal.sym(nanobend.Val, laws.Read.load(code, at, r), code, Load.no_far(code, at, r)(h)) :
        Comm(exec.Exec.defn.near(e, code), exec.Exec.defn.near(Exec.load(e, at, r), _), at, r)
      Comm.defn_near(e, code, at, r))

def Vals.load(vs: List<&2, nanobend.Val>, +at: Nat, +r: exec.Read) -> List<&2, nanobend.Val>:
  match vs:
    case Nil{}:
      Nil{}
    case v <> vs:
      laws.Read.load(v, at, r) <> Vals.load(vs, at, r)

def Parts.rel(p: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, p2: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, +at: Nat, +r: exec.Read) -> Type:
  match p:
    case Done{vs}:
      {p2 == Done{Vals.load(vs, at, r)} : Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>}
    case Fail{exec.Lack{a, t}}:
      Unit
    case Fail{s}:
      Empty

def Parts.bind(
  p: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -p2: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -a: nanobend.Val, +at: Nat, +r: exec.Read,
  h: Parts.rel(p, p2, at, r)
) -> Parts.rel(
  Result.bind(&2, &2, exec.Stop, List<&2, nanobend.Val>, List<&2, nanobend.Val>, p, vs => Done{a <> vs}),
  Result.bind(&2, &2, exec.Stop, List<&2, nanobend.Val>, List<&2, nanobend.Val>, p2, vs => Done{laws.Read.load(a, at, r) <> vs}), at, r):
  match p:
    case Done{vs}:
      %Equal.sym(Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, p2, Done{Vals.load(vs, at, r)}, h) :
        {Result.bind(&2, &2, exec.Stop, List<&2, nanobend.Val>, List<&2, nanobend.Val>, _, vs => Done{laws.Read.load(a, at, r) <> vs}) == Done{Vals.load(a <> vs, at, r)} : Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>}
      {==}
    case Fail{exec.Lack{b, t}}:
      Unit{}
    case Fail{exec.Why{w}}:
      h
    case Fail{exec.Want{b, k1}}:
      h
    case Fail{exec.Stall{b, t, ran, e1, th}}:
      h
    case Fail{exec.Hold{b, w, tu}}:
      h
    case Fail{exec.Wants{b, k1}}:
      h

# A value's parts with a cell read in: its parts, each with it read in.
def Load.parts(n: Nat, v: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Parts.rel(exec.Val.parts(n, v), exec.Val.parts(n, laws.Read.load(v, at, r)), at, r):
  match n v:
    case 1n+(+m) nanobend.VTup{x, +a, +w}:
      Parts.bind(exec.Val.parts(m, w), exec.Val.parts(m, laws.Read.load(w, at, r)), a, at, r, Load.parts(m, w, at, r))
    case 1n+m nanobend.VFar{b, t}:
      Unit{}
    case 1n+m nanobend.VInj{x, s, a}:
      {==}
    case 1n+m nanobend.VRow{k, bits, a}:
      {==}
    case 1n+m nanobend.VNum{x}:
      {==}
    case 1n+m nanobend.VOne{}:
      {==}
    case 0n v:
      {==}

# Comm.bind, the step after told what the first gave.
def Comm.bindd(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>,
  -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -k2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r),
  hk: @e: exec.Exec -> {x == Done{e} : Result<&2, &2, exec.Stop, exec.Exec>} -> Comm(k(e), k2(Exec.load(e, at, r)), at, r)
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, x, k),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2), at, r
):
  match x:
    case Done{+e}:
      h =>
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Done{Exec.load(e, at, r)}, hx(Unit{})) : {Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, _, k2) == Res.load(k(e), at, r) : Result<&2, &2, exec.Stop, exec.Exec>}
        hk(e)({==})(h)
    case Fail{exec.Why{w}}:
      h =>
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) : {Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, _, k2) == Fail{exec.Why{w}} : Result<&2, &2, exec.Stop, exec.Exec>}
        {==}
    case Fail{exec.Want{a, k1}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Want{a, k1}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Lack{a, t}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Lack{a, t}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Stall{a, t, ran, e1, th}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Hold{a, w, tu}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Hold{a, w, tu}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)
    case Fail{exec.Wants{a, k1}}:
      h => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, y, k2) == Res.load(Fail{exec.Wants{a, k1}}, at, r) : Result<&2, &2, exec.Stop, exec.Exec>}, h)

def Res.isdone2(x: Result<&2, &2, exec.Stop, exec.Exec>) -> Bool:
  match x:
    case Done{u}:
      True{}
    case Fail{s}:
      False{}

def Res.got(x: Result<&2, &2, exec.Stop, exec.Exec>, d: exec.Exec) -> exec.Exec:
  match x:
    case Done{e}:
      e
    case Fail{s}:
      d

# A pay leaves the state's tree as it was.
def Pay.tree(e: exec.Exec, +k: Nat, -x: exec.Exec) -> (
  {exec.Exec.pay(e, k) == Done{x} : Result<&2, &2, exec.Stop, exec.Exec>} -> {exec.Exec.tree(x) == exec.Exec.tree(e) : state.Tree}
):
  match e:
    case exec.Exec{+book, +root, +high, +heat, +code, +wait, +main, +gave, +sent}:
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      +left = nanobend.Heat.left(heat)
      Bool.case(
        Nat.is_le(k, left),
        q => ({Bool.pick(R, q, Done{exec.Exec.left(exec.Exec{book, root, high, heat, code, wait, main, gave, sent}, Nat.sub(left, k))}, Fail{exec.Why{"out of work"}}) == Done{x} : R} -> {exec.Exec.tree(x) == root : state.Tree}),
        q => h =>
          %Equal.cong(R, exec.Exec, y => Res.got(y, x), Done{exec.Exec.left(exec.Exec{book, root, high, heat, code, wait, main, gave, sent}, Nat.sub(left, k))}, Done{x}, h) : {exec.Exec.tree(_) == root : state.Tree}
          {==},
        q => h => Empty.absurd({exec.Exec.tree(x) == root : state.Tree}, Bool.clash(Equal.cong(R, Bool, y => Res.isdone2(y), Fail{exec.Why{"out of work"}}, Done{x}, h)))
      )

def Load.free(m: Maybe<&2, state.Entry>, +at: Nat, +r: exec.Read) -> {exec.Exec.inst.free(Entry.mload(m, at, r)) == exec.Exec.inst.free(m) : Bool}:
  match m:
    case Some{state.Cont{coin, main, stat}}:
      {==}
    case Some{state.Busy{}}:
      {==}
    case Some{state.User{key, coin}}:
      {==}
    case None{}:
      {==}

def Load.coin(m: Maybe<&2, state.Entry>, +at: Nat, +r: exec.Read) -> {exec.Exec.inst.coin(Entry.mload(m, at, r)) == exec.Exec.inst.coin(m) : word.U64}:
  match m:
    case Some{state.Cont{coin, main, stat}}:
      {==}
    case Some{state.Busy{}}:
      {==}
    case Some{state.User{key, coin}}:
      {==}
    case None{}:
      {==}

def Comm.must(+e: exec.Exec, ok: Bool, -why: String, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.must(e, ok, why), exec.Exec.must(Exec.load(e, at, r), ok, why), at, r):
  match ok:
    case True{}:
      Comm.done(e, Exec.load(e, at, r), at, r, {==})
    case False{}:
      Comm.why(why, at, r)

# A read at addr, then k; k told that the walk was all in memory.
def Comm.getk_if(
  +key: hash.Hash, w: Maybe<&2, Nat>, -w2: Maybe<&2, Nat>, go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, -go2: Unit -> Result<&2, &2, exec.Stop, exec.Exec>,
  -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -k2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  ew: {w == None{} : Maybe<&2, Nat>} -> {w2 == None{} : Maybe<&2, Nat>},
  hg: {w == None{} : Maybe<&2, Nat>} -> Comm(go(Unit{}), go2(Unit{}), at, r),
  hk: {w == None{} : Maybe<&2, Nat>} -> @x: exec.Exec -> Comm(k(x), k2(Exec.load(x, at, r)), at, r)
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.near.if(key, w, go), k),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.near.if(key, w2, go2), k2), at, r):
  match w:
    case None{}:
      %Equal.sym(Maybe<&2, Nat>, w2, None{}, ew({==})) :
        Comm(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, go(Unit{}), k), Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.near.if(key, _, go2), k2), at, r)
      Comm.bind(go(Unit{}), go2(Unit{}), k, k2, at, r, hg({==}), hk({==}))
    case Some{+b}:
      u => Empty.absurd({Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.near.if(key, w2, go2), k2) == Fail{exec.Want{b, key}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)

def Comm.get_walk(+e: exec.Exec, +addr: hash.Hash, +at: Nat, +r: exec.Read) -> (
  {state.Tree.wants(exec.Exec.tree(e), state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} ->
  Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(exec.Exec.tree(e), addr), 1n), state.State.get.reads(exec.Exec.tree(e), addr)),
    exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(laws.Tree.load_all(exec.Exec.tree(e), at, r), addr), 1n), state.State.get.reads(laws.Tree.load_all(exec.Exec.tree(e), at, r), addr)), at, r)
):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(addr)
  -M = Maybe<&2, Nat>
  h => Equal.twice(M, state.Tree.wants(root, key), None{}, Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
      exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(laws.Tree.load_all(root, at, r), addr), 1n), state.State.get.reads(laws.Tree.load_all(root, at, r), addr)), at, r), h)(h1 => h2 =>
    %Equal.sym(Nat, state.State.get.met(laws.Tree.load_all(root, at, r), addr), state.State.get.met(root, addr), Load.met(root, key, at, r)(h1)) :
      Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
        exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(_, 1n), state.State.get.reads(laws.Tree.load_all(root, at, r), addr)), at, r)
    %Equal.sym(List<&2, Nat>, state.State.get.reads(laws.Tree.load_all(root, at, r), addr), state.State.get.reads(root, addr), Load.reads(root, key, addr, True{}, at, r)(h2)) :
      Comm(exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
        exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(root, addr), 1n), _), at, r)
    Comm.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr), at, r))

# A read at addr, then k, with a cell read in; k told the walk was all in memory.
def Comm.getk(
  +e: exec.Exec, +addr: hash.Hash,
  -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -k2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  +at: Nat, +r: exec.Read,
  hk: {state.Tree.wants(exec.Exec.tree(e), state.Hash.key(addr)) == None{} : Maybe<&2, Nat>} -> @x: exec.Exec -> Comm(k(x), k2(Exec.load(x, at, r)), at, r)
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(e, addr), k),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(Exec.load(e, at, r), addr), k2), at, r):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(addr)
  +lr = laws.Tree.load_all(root, at, r)
  -X = exec.Exec
  %Equal.sym(state.Tree, exec.Exec.tree(Exec.load(e, at, r)), lr, Load.tree(e, at, r)) :
    Comm(Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(e, addr), k),
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.near.if(key, state.Tree.wants(_, key),
        u => exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(_, addr), 1n), state.State.get.reads(_, addr))), k2), at, r)
  Comm.getk_if(key, state.Tree.wants(root, key), state.Tree.wants(lr, key),
    u => exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
    u => exec.Exec.walk(Exec.load(e, at, r), exec.Walk.work(state.State.get.met(lr, addr), 1n), state.State.get.reads(lr, addr)),
    k, k2, at, r,
    Load.wants(root, key, at, r),
    Comm.get_walk(e, addr, at, r),
    hk)

def Comm.why_pre(-what: String, x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read, hx: Comm(x, y, at, r)) ->
  Comm(exec.Exec.why(what, x), exec.Exec.why(what, y), at, r):
  match x:
    case Done{e}:
      u =>
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Done{Exec.load(e, at, r)}, hx(Unit{})) : {exec.Exec.why(what, _) == Done{Exec.load(e, at, r)} : Result<&2, &2, exec.Stop, exec.Exec>}
        {==}
    case Fail{exec.Why{w}}:
      u =>
        %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) : {exec.Exec.why(what, _) == Fail{exec.Why{String.append(what, w)}} : Result<&2, &2, exec.Stop, exec.Exec>}
        {==}
    case Fail{exec.Want{a, k1}}:
      u => Empty.absurd({exec.Exec.why(what, y) == Fail{exec.Want{a, k1}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Lack{a, t}}:
      u => Empty.absurd({exec.Exec.why(what, y) == Fail{exec.Lack{a, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      u => Empty.absurd({exec.Exec.why(what, y) == Fail{exec.Stall{a, t, ran, e1, th}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Hold{a, w, tu}}:
      u => Empty.absurd({exec.Exec.why(what, y) == Fail{exec.Hold{a, w, tu}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Wants{a, k1}}:
      u => Empty.absurd({exec.Exec.why(what, y) == Fail{exec.Wants{a, k1}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)

def Comm.inst_end(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +main: word.U64, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.inst.end(e, addr, coin, main), exec.Exec.inst.end(Exec.load(e, at, r), addr, coin, main), at, r):
  -X = exec.Exec
  +g = exec.Exec.gave(e)
  +stat = {state.Cont{coin, main, g} : state.Entry}
  %Equal.sym(nanobend.Val, exec.Exec.gave(Exec.load(e, at, r)), laws.Read.load(g, at, r), Load.gave(e, at, r)) :
    Comm(exec.Exec.inst.end(e, addr, coin, main),
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.put(Exec.load(e, at, r), addr, state.Cont{coin, main, _}), x => Done{exec.Exec.answer(x, exec.Hash.numbs(addr))}), at, r)
  Comm.bind(exec.Exec.put(e, addr, stat), exec.Exec.put(Exec.load(e, at, r), addr, laws.Entry.load(stat, at, r)),
    x => Done{exec.Exec.answer(x, exec.Hash.numbs(addr))}, x => Done{exec.Exec.answer(x, exec.Hash.numbs(addr))}, at, r,
    Comm.put(e, addr, stat, at, r),
    x => Comm.answer(x, exec.Hash.numbs(addr), at, r))

def Comm.after(+x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, then: exec.Then, +at: Nat, +r: exec.Read, hx: Comm(x, y, at, r)) ->
  Comm(exec.Exec.after(x, then), exec.Exec.after(y, then), at, r):
  match then:
    case exec.ThenInst{+addr, +coin, +main}:
      Comm.bind(exec.Exec.why("Inst: ", x), exec.Exec.why("Inst: ", y),
        e => exec.Exec.inst.end(e, addr, coin, main), e => exec.Exec.inst.end(e, addr, coin, main), at, r,
        Comm.why_pre("Inst: ", x, y, at, r, hx),
        e => Comm.inst_end(e, addr, coin, main, at, r))
    case exec.ThenCall{}:
      Comm.after_plain(x, y, at, r, hx)
    case exec.ThenFirst{}:
      Comm.after_plain(x, y, at, r, hx)

def Comm.call_k(+x: exec.Exec, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.after(exec.Exec.call.go(x, then), then), exec.Exec.after(exec.Exec.call.go(Exec.load(x, at, r), then), then), at, r):
  Comm.after(exec.Exec.call.go(x, then), exec.Exec.call.go(Exec.load(x, at, r), then), then, at, r, Comm.call_go(x, then, at, r, eng))

def Comm.call(+e: exec.Exec, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.call(e, then), exec.Exec.call(Exec.load(e, at, r), then), at, r):
  Comm.bind(exec.Exec.pay(e, exec.WORK_CALL()), exec.Exec.pay(Exec.load(e, at, r), exec.WORK_CALL()),
    x => exec.Exec.after(exec.Exec.call.go(x, then), then), x => exec.Exec.after(exec.Exec.call.go(x, then), then), at, r,
    Comm.pay(e, exec.WORK_CALL(), at, r),
    x => Comm.call_k(x, then, at, r, eng))

def Comm.finish(+x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, then: exec.Then, +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r), eng: {laws.Read.kept(r) == True{} : Bool}
) -> Comm(exec.Exec.finish(x, then), exec.Exec.finish(y, then), at, r):
  match then:
    case exec.ThenInst{+addr, +coin, +main}:
      Comm.bind(exec.Exec.after(x, exec.ThenInst{addr, coin, main}), exec.Exec.after(y, exec.ThenInst{addr, coin, main}),
        e => exec.Exec.call(e, exec.ThenCall{}), e => exec.Exec.call(e, exec.ThenCall{}), at, r,
        Comm.after(x, y, exec.ThenInst{addr, coin, main}, at, r, hx),
        e => Comm.call(e, exec.ThenCall{}, at, r, eng))
    case exec.ThenCall{}:
      Comm.after(x, y, exec.ThenCall{}, at, r, hx)
    case exec.ThenFirst{}:
      Comm.after(x, y, exec.ThenFirst{}, at, r, hx)

# Exec.inst.go with its Book, its self and its tree given.
def Inst.gen(
  +e: exec.Exec, +book: nanobend.Book, self: hash.Hash, +root: state.Tree, +main: word.U64, +init: word.U64, salt: word.U64, argm: nanobend.Val
) -> Result<&2, &2, exec.Stop, exec.Exec>:
  +size = word.U64.from_u32(nanobend.Book.size(book))
  known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
  +d = nanobend.Book.def(book, word.U64.lo(init))
  stat = vm.Def.main(book, nanobend.Book.def(book, word.U64.lo(main)))
  fits = exec.Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(self, salt)
  +at = state.State.get(root, addr)
  fun = nanobend.Def.fun(d)
  +then = {exec.ThenInst{addr, exec.Exec.inst.coin(at), main} : exec.Then}
  do Result<&2, &2, exec.Stop, exec.Exec>:
    e : exec.Exec <- exec.Exec.pay(e, exec.WORK_INST())
    e : exec.Exec <- exec.Exec.get(e, addr)
    e : exec.Exec <- exec.Exec.must(e, known, "Inst: the Book has no such entry")
    e : exec.Exec <- exec.Exec.must(e, fits, "Inst: not a main and the init of its state")
    e : exec.Exec <- exec.Exec.must(e, exec.Exec.inst.free(at), "Inst: the address is taken")
    exec.Exec.after(exec.Exec.run(e, fun, argm, then), then)

def Inst.gen_is(+e: exec.Exec, +main: word.U64, +init: word.U64, salt: word.U64, argm: nanobend.Val) ->
  {exec.Exec.inst.go(e, main, init, salt, argm) == Inst.gen(e, exec.Exec.book(e), exec.Exec.self(e), exec.Exec.tree(e), main, init, salt, argm) : Result<&2, &2, exec.Stop, exec.Exec>}:
  {==}

def Comm.inst_run(+x: exec.Exec, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.after(exec.Exec.run(x, fun, argm, then), then), exec.Exec.after(exec.Exec.run(Exec.load(x, at, r), fun, laws.Read.load(argm, at, r), then), then), at, r):
  Comm.after(exec.Exec.run(x, fun, argm, then), exec.Exec.run(Exec.load(x, at, r), fun, laws.Read.load(argm, at, r), then), then, at, r,
    Comm.run(x, fun, argm, then, at, r, eng))

def Comm.inst_m3(+x: exec.Exec, +free: Bool, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, free, "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then)),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(Exec.load(x, at, r), free, "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, laws.Read.load(argm, at, r), then), then)), at, r):
  Comm.bind(exec.Exec.must(x, free, "Inst: the address is taken"), exec.Exec.must(Exec.load(x, at, r), free, "Inst: the address is taken"),
    y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then), y => exec.Exec.after(exec.Exec.run(y, fun, laws.Read.load(argm, at, r), then), then), at, r,
    Comm.must(x, free, "Inst: the address is taken", at, r),
    y => Comm.inst_run(y, fun, argm, then, at, r, eng))

def Comm.inst_m2(+x: exec.Exec, +fits: Bool, +free: Bool, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, fits, "Inst: not a main and the init of its state"), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, free, "Inst: the address is taken"), z => exec.Exec.after(exec.Exec.run(z, fun, argm, then), then))),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(Exec.load(x, at, r), fits, "Inst: not a main and the init of its state"), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, free, "Inst: the address is taken"), z => exec.Exec.after(exec.Exec.run(z, fun, laws.Read.load(argm, at, r), then), then))), at, r):
  Comm.bind(exec.Exec.must(x, fits, "Inst: not a main and the init of its state"), exec.Exec.must(Exec.load(x, at, r), fits, "Inst: not a main and the init of its state"),
    y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, free, "Inst: the address is taken"), z => exec.Exec.after(exec.Exec.run(z, fun, argm, then), then)),
    y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, free, "Inst: the address is taken"), z => exec.Exec.after(exec.Exec.run(z, fun, laws.Read.load(argm, at, r), then), then)), at, r,
    Comm.must(x, fits, "Inst: not a main and the init of its state", at, r),
    y => Comm.inst_m3(y, free, fun, argm, then, at, r, eng))

def Comm.inst_m1(+x: exec.Exec, +known: Bool, +fits: Bool, +free: Bool, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, known, "Inst: the Book has no such entry"), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, free, "Inst: the address is taken"), w => exec.Exec.after(exec.Exec.run(w, fun, argm, then), then)))),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(Exec.load(x, at, r), known, "Inst: the Book has no such entry"), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, free, "Inst: the address is taken"), w => exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), then), then)))), at, r):
  Comm.bind(exec.Exec.must(x, known, "Inst: the Book has no such entry"), exec.Exec.must(Exec.load(x, at, r), known, "Inst: the Book has no such entry"),
    y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, free, "Inst: the address is taken"), w => exec.Exec.after(exec.Exec.run(w, fun, argm, then), then))),
    y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, free, "Inst: the address is taken"), w => exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), then), then))), at, r,
    Comm.must(x, known, "Inst: the Book has no such entry", at, r),
    y => Comm.inst_m2(y, fits, free, fun, argm, then, at, r, eng))

def Inst.then(-addr: hash.Hash, m: Maybe<&2, state.Entry>, -main: word.U64, +at: Nat, +r: exec.Read) ->
  {exec.ThenInst{addr, exec.Exec.inst.coin(Entry.mload(m, at, r)), main} == exec.ThenInst{addr, exec.Exec.inst.coin(m), main} : exec.Then}:
  Equal.cong(word.U64, exec.Then, x => exec.ThenInst{addr, x, main}, exec.Exec.inst.coin(Entry.mload(m, at, r)), exec.Exec.inst.coin(m), Load.coin(m, at, r))

# The Inst's read of its address and what follows, with a cell read in.
def Comm.inst_get(
  +x1: exec.Exec, +root: state.Tree, +addr: hash.Hash, +known: Bool, +fits: Bool, +fun: nanobend.Fun, +argm: nanobend.Val, +main: word.U64,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  eqt: {exec.Exec.tree(x1) == root : state.Tree}
) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(x1, addr), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
        Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, exec.Exec.inst.free(state.State.get(root, addr)), "Inst: the address is taken"), w =>
          exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(state.State.get(root, addr)), main}), exec.ThenInst{addr, exec.Exec.inst.coin(state.State.get(root, addr)), main}))))),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(Exec.load(x1, at, r), addr), y =>
    Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
      Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
        Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(z, exec.Exec.inst.free(state.State.get(laws.Tree.load_all(root, at, r), addr)), "Inst: the address is taken"), w =>
          exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), exec.ThenInst{addr, exec.Exec.inst.coin(state.State.get(laws.Tree.load_all(root, at, r), addr)), main}),
            exec.ThenInst{addr, exec.Exec.inst.coin(state.State.get(laws.Tree.load_all(root, at, r), addr)), main}))))), at, r):
  +key = state.Hash.key(addr)
  +m = state.State.get(root, addr)
  +m2 = state.State.get(laws.Tree.load_all(root, at, r), addr)
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  -X = exec.Exec
  Comm.getk(x1, addr,
    y => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
          exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m), main})))),
    y => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m2), "Inst: the address is taken"), w =>
          exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), exec.ThenInst{addr, exec.Exec.inst.coin(m2), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m2), main})))),
    at, r,
    h => y =>
      h2 = Equal.trans(Maybe<&2, Nat>, state.Tree.wants(root, key), state.Tree.wants(exec.Exec.tree(x1), key), None{},
        Equal.cong(state.Tree, Maybe<&2, Nat>, t => state.Tree.wants(t, key), root, exec.Exec.tree(x1), Equal.sym(state.Tree, exec.Exec.tree(x1), root, eqt)), h)
      %Equal.sym(Maybe<&2, state.Entry>, m2, Entry.mload(m, at, r), Load.get(root, key, addr, at, r)(h2)) : Comm(
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m), main})))),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(Exec.load(y, at, r), known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(_), "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), exec.ThenInst{addr, exec.Exec.inst.coin(_), main}), exec.ThenInst{addr, exec.Exec.inst.coin(_), main})))), at, r)
      %Equal.sym(Bool, exec.Exec.inst.free(Entry.mload(m, at, r)), exec.Exec.inst.free(m), Load.free(m, at, r)) : Comm(
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m), main})))),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(Exec.load(y, at, r), known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, _, "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), exec.ThenInst{addr, exec.Exec.inst.coin(Entry.mload(m, at, r)), main}), exec.ThenInst{addr, exec.Exec.inst.coin(Entry.mload(m, at, r)), main})))), at, r)
      %Equal.sym(exec.Then, exec.ThenInst{addr, exec.Exec.inst.coin(Entry.mload(m, at, r)), main}, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}, Inst.then(addr, m, main, at, r)) : Comm(
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m), main})))),
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(Exec.load(y, at, r), known, "Inst: the Book has no such entry"), y =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
            Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
              exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), _), _)))), at, r)
      Comm.inst_m1(y, known, fits, exec.Exec.inst.free(m), fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}, at, r, eng))

def Comm.inst_gen(
  +e: exec.Exec, +book: nanobend.Book, +self: hash.Hash, +root: state.Tree, +main: word.U64, +init: word.U64, +salt: word.U64, +argm: nanobend.Val,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, eqt: {exec.Exec.tree(e) == root : state.Tree}
) -> Comm(Inst.gen(e, book, self, root, main, init, salt, argm), Inst.gen(Exec.load(e, at, r), book, self, laws.Tree.load_all(root, at, r), main, init, salt, laws.Read.load(argm, at, r)), at, r):
  +size = word.U64.from_u32(nanobend.Book.size(book))
  +known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
  +d = nanobend.Book.def(book, word.U64.lo(init))
  +stat = vm.Def.main(book, nanobend.Book.def(book, word.U64.lo(main)))
  +fits = exec.Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(self, salt)
  +fun = nanobend.Def.fun(d)
  -X = exec.Exec
  -m = state.State.get(root, addr)
  -m2 = state.State.get(laws.Tree.load_all(root, at, r), addr)
  Comm.bindd(exec.Exec.pay(e, exec.WORK_INST()), exec.Exec.pay(Exec.load(e, at, r), exec.WORK_INST()),
    y => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(y, addr), y =>
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m), "Inst: the address is taken"), w =>
            exec.Exec.after(exec.Exec.run(w, fun, argm, exec.ThenInst{addr, exec.Exec.inst.coin(m), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m), main}))))),
    y => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(y, addr), y =>
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y =>
        Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), z =>
          Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.must(z, exec.Exec.inst.free(m2), "Inst: the address is taken"), w =>
            exec.Exec.after(exec.Exec.run(w, fun, laws.Read.load(argm, at, r), exec.ThenInst{addr, exec.Exec.inst.coin(m2), main}), exec.ThenInst{addr, exec.Exec.inst.coin(m2), main}))))),
    at, r,
    Comm.pay(e, exec.WORK_INST(), at, r),
    x1 => hx1 => Comm.inst_get(x1, root, addr, known, fits, fun, argm, main, at, r, eng,
      Equal.trans(state.Tree, exec.Exec.tree(x1), exec.Exec.tree(e), root, Pay.tree(e, exec.WORK_INST(), x1)(hx1), eqt)))

# An Inst's step, with a cell read in.
def Comm.inst_go(+e: exec.Exec, +main: word.U64, +init: word.U64, +salt: word.U64, +argm: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.inst.go(e, main, init, salt, argm), exec.Exec.inst.go(Exec.load(e, at, r), main, init, salt, laws.Read.load(argm, at, r)), at, r):
  -R = Result<&2, &2, exec.Stop, exec.Exec>
  +book = exec.Exec.book(e)
  +self = exec.Exec.self(e)
  +root = exec.Exec.tree(e)
  %Equal.sym(nanobend.Book, exec.Exec.book(Exec.load(e, at, r)), book, Load.book(e, at, r)) :
    Comm(Inst.gen(e, book, self, root, main, init, salt, argm), Inst.gen(Exec.load(e, at, r), _, exec.Exec.self(Exec.load(e, at, r)), exec.Exec.tree(Exec.load(e, at, r)), main, init, salt, laws.Read.load(argm, at, r)), at, r)
  %Equal.sym(hash.Hash, exec.Exec.self(Exec.load(e, at, r)), self, Load.self(e, at, r)) :
    Comm(Inst.gen(e, book, self, root, main, init, salt, argm), Inst.gen(Exec.load(e, at, r), book, _, exec.Exec.tree(Exec.load(e, at, r)), main, init, salt, laws.Read.load(argm, at, r)), at, r)
  %Equal.sym(state.Tree, exec.Exec.tree(Exec.load(e, at, r)), laws.Tree.load_all(root, at, r), Load.tree(e, at, r)) :
    Comm(Inst.gen(e, book, self, root, main, init, salt, argm), Inst.gen(Exec.load(e, at, r), book, self, _, main, init, salt, laws.Read.load(argm, at, r)), at, r)
  Comm.inst_gen(e, book, self, root, main, init, salt, argm, at, r, eng, {==})

def Comm.inst_four(
  +e: exec.Exec, +m: nanobend.Val, +i: nanobend.Val, +s: nanobend.Val, +a: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}
) -> Comm(
  exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
  exec.Exec.inst.go(Exec.load(e, at, r), nanobend.Val.numb(laws.Read.load(m, at, r)), nanobend.Val.numb(laws.Read.load(i, at, r)), nanobend.Val.numb(laws.Read.load(s, at, r)), laws.Read.load(a, at, r)), at, r):
  -B = Bool
  -U = word.U64
  Equal.twice(B, laws.Val.top_kept(laws.Read.val(r)), True{}, Comm(
    exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
    exec.Exec.inst.go(Exec.load(e, at, r), nanobend.Val.numb(laws.Read.load(m, at, r)), nanobend.Val.numb(laws.Read.load(i, at, r)), nanobend.Val.numb(laws.Read.load(s, at, r)), laws.Read.load(a, at, r)), at, r), hc)(h1 => h23 => Equal.twice(B, laws.Val.top_kept(laws.Read.val(r)), True{}, Comm(
    exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
    exec.Exec.inst.go(Exec.load(e, at, r), nanobend.Val.numb(laws.Read.load(m, at, r)), nanobend.Val.numb(laws.Read.load(i, at, r)), nanobend.Val.numb(laws.Read.load(s, at, r)), laws.Read.load(a, at, r)), at, r), h23)(h2 => h3 =>
    %Equal.sym(U, nanobend.Val.numb(laws.Read.load(m, at, r)), nanobend.Val.numb(m), Load.numb(m, at, r, h1)) :
      Comm(exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
        exec.Exec.inst.go(Exec.load(e, at, r), _, nanobend.Val.numb(laws.Read.load(i, at, r)), nanobend.Val.numb(laws.Read.load(s, at, r)), laws.Read.load(a, at, r)), at, r)
    %Equal.sym(U, nanobend.Val.numb(laws.Read.load(i, at, r)), nanobend.Val.numb(i), Load.numb(i, at, r, h2)) :
      Comm(exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
        exec.Exec.inst.go(Exec.load(e, at, r), nanobend.Val.numb(m), _, nanobend.Val.numb(laws.Read.load(s, at, r)), laws.Read.load(a, at, r)), at, r)
    %Equal.sym(U, nanobend.Val.numb(laws.Read.load(s, at, r)), nanobend.Val.numb(s), Load.numb(s, at, r, h3)) :
      Comm(exec.Exec.inst.go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a),
        exec.Exec.inst.go(Exec.load(e, at, r), nanobend.Val.numb(m), nanobend.Val.numb(i), _, laws.Read.load(a, at, r)), at, r)
    Comm.inst_go(e, nanobend.Val.numb(m), nanobend.Val.numb(i), nanobend.Val.numb(s), a, at, r, eng)))

def Comm.inst_vs(
  +e: exec.Exec, vs: List<&2, nanobend.Val>, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}
) -> Comm(exec.Exec.inst.of(e, Done{vs}), exec.Exec.inst.of(Exec.load(e, at, r), Done{Vals.load(vs, at, r)}), at, r):
  match vs:
    case m <> i <> s <> a <> Nil{}:
      Comm.inst_four(e, m, i, s, a, at, r, eng, hc)
    case m <> i <> s <> a <> b <> rest:
      Comm.why("Inst: no such action", at, r)
    case m <> i <> s <> Nil{}:
      Comm.why("Inst: no such action", at, r)
    case m <> i <> Nil{}:
      Comm.why("Inst: no such action", at, r)
    case m <> Nil{}:
      Comm.why("Inst: no such action", at, r)
    case Nil{}:
      Comm.why("Inst: no such action", at, r)

def Comm.inst_of(
  +e: exec.Exec, p: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -p2: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, +at: Nat, +r: exec.Read,
  eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool},
  hp: Parts.rel(p, p2, at, r)
) -> Comm(exec.Exec.inst.of(e, p), exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r):
  match p:
    case Done{vs}:
      %Equal.sym(Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, p2, Done{Vals.load(vs, at, r)}, hp) :
        Comm(exec.Exec.inst.of(e, Done{vs}), exec.Exec.inst.of(Exec.load(e, at, r), _), at, r)
      Comm.inst_vs(e, vs, at, r, eng, hc)
    case Fail{exec.Lack{a, t}}:
      u => Empty.absurd({exec.Exec.inst.of(Exec.load(e, at, r), p2) == Fail{exec.Lack{a, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Why{w}}:
      Empty.absurd(Comm(Fail{exec.Why{w}}, exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Want{a, k1}}:
      Empty.absurd(Comm(Fail{exec.Want{a, k1}}, exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Empty.absurd(Comm(Fail{exec.Stall{a, t, ran, e1, th}}, exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(Comm(Fail{exec.Hold{a, w, tu}}, exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Wants{a, k1}}:
      Empty.absurd(Comm(Fail{exec.Wants{a, k1}}, exec.Exec.inst.of(Exec.load(e, at, r), p2), at, r), hp)

def Comm.inst(+e: exec.Exec, +v: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.inst(e, v), exec.Exec.inst(Exec.load(e, at, r), laws.Read.load(v, at, r)), at, r):
  Comm.inst_of(e, exec.Val.parts(3n, v), exec.Val.parts(3n, laws.Read.load(v, at, r)), at, r, eng, hc, Load.parts(3n, v, at, r))

# Send
# ----

def Load.from(m: Maybe<&2, state.Entry>, +coin: word.U64, +at: Nat, +r: exec.Read) ->
  {exec.Exec.send.from(Entry.mload(m, at, r), coin) == exec.Exec.send.from(m, coin) : Maybe<&2, state.Entry>}:
  match m:
    case Some{state.User{key, have}}:
      {==}
    case Some{state.Cont{have, n, stat}}:
      {==}
    case Some{state.Busy{}}:
      {==}
    case None{}:
      {==}

def Comm.send_put_c(+x: exec.Exec, +self: hash.Hash, c: Bool, +key: hash.Hash, +left: word.U64, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.put(x, self, Bool.pick(Maybe<&2, state.Entry>, c, None{}, Some{state.User{key, left}})),
    exec.Exec.send.put(Exec.load(x, at, r), self, Bool.pick(Maybe<&2, state.Entry>, c, None{}, Some{state.User{key, left}})), at, r):
  match c:
    case True{}:
      Comm.why("Send: not enough coin", at, r)
    case False{}:
      Comm.put(x, self, state.User{key, left}, at, r)

def Comm.send_put_from(+x: exec.Exec, +self: hash.Hash, m: Maybe<&2, state.Entry>, +coin: word.U64, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.put(x, self, exec.Exec.send.from(m, coin)), exec.Exec.send.put(Exec.load(x, at, r), self, exec.Exec.send.from(m, coin)), at, r):
  match m:
    case Some{state.User{+key, +have}}:
      Comm.send_put_c(x, self, word.U64.is_lt(have, coin), key, word.U64.sub(have, coin), at, r)
    case Some{state.Cont{have, n, stat}}:
      Comm.why("Send: not enough coin", at, r)
    case Some{state.Busy{}}:
      Comm.why("Send: not enough coin", at, r)
    case None{}:
      Comm.why("Send: not enough coin", at, r)

def Comm.take_one(+e: exec.Exec, +self: hash.Hash, +coin: word.U64, +at: Nat, +r: exec.Read) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(e, self), x => exec.Exec.send.put(x, self, exec.Exec.send.from(state.State.get(exec.Exec.tree(e), self), coin))),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(Exec.load(e, at, r), self), x => exec.Exec.send.put(x, self, exec.Exec.send.from(state.State.get(exec.Exec.tree(Exec.load(e, at, r)), self), coin))), at, r):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(self)
  +m = state.State.get(root, self)
  -X = exec.Exec
  %Equal.sym(state.Tree, exec.Exec.tree(Exec.load(e, at, r)), laws.Tree.load_all(root, at, r), Load.tree(e, at, r)) : Comm(
    Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(e, self), x => exec.Exec.send.put(x, self, exec.Exec.send.from(m, coin))),
    Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(Exec.load(e, at, r), self), x => exec.Exec.send.put(x, self, exec.Exec.send.from(state.State.get(_, self), coin))), at, r)
  Comm.getk(e, self,
    x => exec.Exec.send.put(x, self, exec.Exec.send.from(m, coin)),
    x => exec.Exec.send.put(x, self, exec.Exec.send.from(state.State.get(laws.Tree.load_all(root, at, r), self), coin)), at, r,
    h => x =>
      %Equal.sym(Maybe<&2, state.Entry>, state.State.get(laws.Tree.load_all(root, at, r), self), Entry.mload(m, at, r), Load.get(root, key, self, at, r)(h)) :
        Comm(exec.Exec.send.put(x, self, exec.Exec.send.from(m, coin)), exec.Exec.send.put(Exec.load(x, at, r), self, exec.Exec.send.from(_, coin)), at, r)
      %Equal.sym(Maybe<&2, state.Entry>, exec.Exec.send.from(Entry.mload(m, at, r), coin), exec.Exec.send.from(m, coin), Load.from(m, coin, at, r)) :
        Comm(exec.Exec.send.put(x, self, exec.Exec.send.from(m, coin)), exec.Exec.send.put(Exec.load(x, at, r), self, _), at, r)
      Comm.send_put_from(x, self, m, coin, at, r))

def Comm.take_go(+e: exec.Exec, +coin: word.U64, wait: List<&2, exec.Call>, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.take.go(e, coin, wait), exec.Exec.send.take.go(Exec.load(e, at, r), coin, Calls.load(wait, at, r)), at, r):
  match wait:
    case exec.Call{+self, from, n, have, stat} <> Nil{}:
      Comm.take_one(e, self, coin, at, r)
    case exec.Call{self, from, n, +have, stat} <> exec.Call{s2, f2, n2, c2, st2} <> w2:
      +left = word.U64.sub(have, coin)
      -w = {exec.Call{self, from, n, left, stat} <> exec.Call{s2, f2, n2, c2, st2} <> w2 : List<&2, exec.Call>}
      Comm.pick(word.U64.is_lt(have, coin),
        Fail{exec.Why{"Send: not enough coin"}}, Done{exec.Exec.wait(e, w)},
        Fail{exec.Why{"Send: not enough coin"}}, Done{exec.Exec.wait(Exec.load(e, at, r), Calls.load(w, at, r))}, at, r,
        Comm.why("Send: not enough coin", at, r),
        Comm.done(exec.Exec.wait(e, w), exec.Exec.wait(Exec.load(e, at, r), Calls.load(w, at, r)), at, r, Load.wait(e, w, at, r)))
    case Nil{}:
      Comm.why("Send: not enough coin", at, r)

def Comm.take(+e: exec.Exec, +coin: word.U64, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.take(e, coin), exec.Exec.send.take(Exec.load(e, at, r), coin), at, r):
  %Equal.sym(List<&2, exec.Call>, exec.Exec.calls(Exec.load(e, at, r)), Calls.load(exec.Exec.calls(e), at, r), Load.calls(e, at, r)) :
    Comm(exec.Exec.send.take(e, coin), exec.Exec.send.take.go(Exec.load(e, at, r), coin, _), at, r)
  Comm.take_go(e, coin, exec.Exec.calls(e), at, r)

def Load.into(e: exec.Exec, -coin: word.U64, -argm: nanobend.Val, into: exec.Call, +at: Nat, +r: exec.Read) -> {
  exec.Exec.send.into(Exec.load(e, at, r), coin, laws.Read.load(argm, at, r), Calls.load1(into, at, r))
  == Exec.load(exec.Exec.send.into(e, coin, argm, into), at, r) : exec.Exec
}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match into:
        case exec.Call{s, f, n, c, st}:
          {==}

def Comm.send_in(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +into: exec.Call, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.in(e, addr, coin, argm, into), exec.Exec.send.in(Exec.load(e, at, r), addr, coin, laws.Read.load(argm, at, r), Calls.load1(into, at, r)), at, r):
  Comm.bind(exec.Exec.take(e, addr), exec.Exec.take(Exec.load(e, at, r), addr),
    x => Done{exec.Exec.send.into(x, coin, argm, into)}, x => Done{exec.Exec.send.into(x, coin, laws.Read.load(argm, at, r), Calls.load1(into, at, r))}, at, r,
    Comm.put(e, addr, state.Busy{}, at, r),
    x => Comm.done(exec.Exec.send.into(x, coin, argm, into), exec.Exec.send.into(Exec.load(x, at, r), coin, laws.Read.load(argm, at, r), Calls.load1(into, at, r)), at, r,
      Load.into(x, coin, argm, into, at, r)))

def Comm.give_answer(+e: exec.Exec, +addr: hash.Hash, +entry: state.Entry, +at: Nat, +r: exec.Read) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.put(e, addr, entry), x => Done{exec.Exec.answer(x, [])}),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.put(Exec.load(e, at, r), addr, laws.Entry.load(entry, at, r)), x => Done{exec.Exec.answer(x, [])}), at, r):
  Comm.bind(exec.Exec.put(e, addr, entry), exec.Exec.put(Exec.load(e, at, r), addr, laws.Entry.load(entry, at, r)),
    x => Done{exec.Exec.answer(x, [])}, x => Done{exec.Exec.answer(x, [])}, at, r,
    Comm.put(e, addr, entry, at, r),
    x => Comm.answer(x, [], at, r))

def Comm.send_give(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, to: Maybe<&2, state.Entry>, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.give(e, addr, coin, argm, to), exec.Exec.send.give(Exec.load(e, at, r), addr, coin, laws.Read.load(argm, at, r), Entry.mload(to, at, r)), at, r):
  match to:
    case None{}:
      Comm.give_answer(e, addr, state.User{addr, coin}, at, r)
    case Some{state.User{+key, +have}}:
      Comm.give_answer(e, addr, state.User{key, word.U64.add(have, coin)}, at, r)
    case Some{state.Cont{+have, +n, +stat}}:
      +self = exec.Exec.self(e)
      +have = word.U64.add(have, coin)
      %Equal.sym(hash.Hash, exec.Exec.self(Exec.load(e, at, r)), self, Load.self(e, at, r)) :
        Comm(exec.Exec.send.in(e, addr, coin, argm, exec.Call{addr, self, n, have, stat}),
          exec.Exec.send.in(Exec.load(e, at, r), addr, coin, laws.Read.load(argm, at, r), exec.Call{addr, _, n, have, laws.Read.load(stat, at, r)}), at, r)
      Comm.send_in(e, addr, coin, argm, exec.Call{addr, self, n, have, stat}, at, r)
    case Some{state.Busy{}}:
      Comm.why("Send: the contract is waiting", at, r)

def Comm.send_to(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.to(e, addr, coin, argm), exec.Exec.send.to(Exec.load(e, at, r), addr, coin, laws.Read.load(argm, at, r)), at, r):
  +root = exec.Exec.tree(e)
  +key = state.Hash.key(addr)
  +to = state.State.get(root, addr)
  -X = exec.Exec
  %Equal.sym(state.Tree, exec.Exec.tree(Exec.load(e, at, r)), laws.Tree.load_all(root, at, r), Load.tree(e, at, r)) : Comm(
    Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(e, addr), x => exec.Exec.send.give(x, addr, coin, argm, to)),
    Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.get(Exec.load(e, at, r), addr), x => exec.Exec.send.give(x, addr, coin, laws.Read.load(argm, at, r), state.State.get(_, addr))), at, r)
  Comm.getk(e, addr,
    x => exec.Exec.send.give(x, addr, coin, argm, to),
    x => exec.Exec.send.give(x, addr, coin, laws.Read.load(argm, at, r), state.State.get(laws.Tree.load_all(root, at, r), addr)), at, r,
    h => x =>
      %Equal.sym(Maybe<&2, state.Entry>, state.State.get(laws.Tree.load_all(root, at, r), addr), Entry.mload(to, at, r), Load.get(root, key, addr, at, r)(h)) :
        Comm(exec.Exec.send.give(x, addr, coin, argm, to), exec.Exec.send.give(Exec.load(x, at, r), addr, coin, laws.Read.load(argm, at, r), _), at, r)
      Comm.send_give(x, addr, coin, argm, to, at, r))

def Comm.send_k(+x: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +at: Nat, +r: exec.Read) -> Comm(
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm)),
  Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(Exec.load(x, at, r), coin), y => exec.Exec.send.to(y, addr, coin, laws.Read.load(argm, at, r))), at, r):
  Comm.bind(exec.Exec.send.take(x, coin), exec.Exec.send.take(Exec.load(x, at, r), coin),
    y => exec.Exec.send.to(y, addr, coin, argm), y => exec.Exec.send.to(y, addr, coin, laws.Read.load(argm, at, r)), at, r,
    Comm.take(x, coin, at, r),
    y => Comm.send_to(y, addr, coin, argm, at, r))

def Comm.send_go(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +at: Nat, +r: exec.Read) ->
  Comm(exec.Exec.send.go(e, addr, coin, argm), exec.Exec.send.go(Exec.load(e, at, r), addr, coin, laws.Read.load(argm, at, r)), at, r):
  -X = exec.Exec
  Comm.bind(exec.Exec.pay(e, exec.WORK_SEND()), exec.Exec.pay(Exec.load(e, at, r), exec.WORK_SEND()),
    x => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm)),
    x => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, laws.Read.load(argm, at, r))), at, r,
    Comm.pay(e, exec.WORK_SEND(), at, r),
    x => Comm.send_k(x, addr, coin, argm, at, r))

def Comm.send_three(+e: exec.Exec, +a: nanobend.Val, +co: nanobend.Val, +m: nanobend.Val, +at: Nat, +r: exec.Read, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) -> Comm(
  Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(a), u => exec.Exec.send.go(e, vm.Val.hash(a), nanobend.Val.numb(co), m)),
  Result.bind(&2, &2, exec.Stop, Unit, exec.Exec, exec.Val.near(laws.Read.load(a, at, r)), u =>
    exec.Exec.send.go(Exec.load(e, at, r), vm.Val.hash(laws.Read.load(a, at, r)), nanobend.Val.numb(laws.Read.load(co, at, r)), laws.Read.load(m, at, r))), at, r):
  Comm.vnear(a, u => exec.Exec.send.go(e, vm.Val.hash(a), nanobend.Val.numb(co), m),
    u => exec.Exec.send.go(Exec.load(e, at, r), vm.Val.hash(laws.Read.load(a, at, r)), nanobend.Val.numb(laws.Read.load(co, at, r)), laws.Read.load(m, at, r)), at, r,
    h =>
      %Equal.sym(nanobend.Val, laws.Read.load(a, at, r), a, Load.no_far(a, at, r)(h)) :
        Comm(exec.Exec.send.go(e, vm.Val.hash(a), nanobend.Val.numb(co), m), exec.Exec.send.go(Exec.load(e, at, r), vm.Val.hash(_), nanobend.Val.numb(laws.Read.load(co, at, r)), laws.Read.load(m, at, r)), at, r)
      %Equal.sym(word.U64, nanobend.Val.numb(laws.Read.load(co, at, r)), nanobend.Val.numb(co), Load.numb(co, at, r, hc)) :
        Comm(exec.Exec.send.go(e, vm.Val.hash(a), nanobend.Val.numb(co), m), exec.Exec.send.go(Exec.load(e, at, r), vm.Val.hash(a), _, laws.Read.load(m, at, r)), at, r)
      Comm.send_go(e, vm.Val.hash(a), nanobend.Val.numb(co), m, at, r))

def Comm.send_vs(+e: exec.Exec, vs: List<&2, nanobend.Val>, +at: Nat, +r: exec.Read, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.send.of(e, Done{vs}), exec.Exec.send.of(Exec.load(e, at, r), Done{Vals.load(vs, at, r)}), at, r):
  match vs:
    case a <> co <> m <> Nil{}:
      Comm.send_three(e, a, co, m, at, r, hc)
    case a <> co <> m <> b <> rest:
      Comm.why("Send: no such action", at, r)
    case a <> co <> Nil{}:
      Comm.why("Send: no such action", at, r)
    case a <> Nil{}:
      Comm.why("Send: no such action", at, r)
    case Nil{}:
      Comm.why("Send: no such action", at, r)

def Comm.send_of(
  +e: exec.Exec, p: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, -p2: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, +at: Nat, +r: exec.Read,
  hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hp: Parts.rel(p, p2, at, r)
) -> Comm(exec.Exec.send.of(e, p), exec.Exec.send.of(Exec.load(e, at, r), p2), at, r):
  match p:
    case Done{vs}:
      %Equal.sym(Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, p2, Done{Vals.load(vs, at, r)}, hp) :
        Comm(exec.Exec.send.of(e, Done{vs}), exec.Exec.send.of(Exec.load(e, at, r), _), at, r)
      Comm.send_vs(e, vs, at, r, hc)
    case Fail{exec.Lack{a, t}}:
      u => Empty.absurd({exec.Exec.send.of(Exec.load(e, at, r), p2) == Fail{exec.Lack{a, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Why{w}}:
      Empty.absurd(Comm(Fail{exec.Why{w}}, exec.Exec.send.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Want{a, k1}}:
      Empty.absurd(Comm(Fail{exec.Want{a, k1}}, exec.Exec.send.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Empty.absurd(Comm(Fail{exec.Stall{a, t, ran, e1, th}}, exec.Exec.send.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(Comm(Fail{exec.Hold{a, w, tu}}, exec.Exec.send.of(Exec.load(e, at, r), p2), at, r), hp)
    case Fail{exec.Wants{a, k1}}:
      Empty.absurd(Comm(Fail{exec.Wants{a, k1}}, exec.Exec.send.of(Exec.load(e, at, r), p2), at, r), hp)

def Comm.send(+e: exec.Exec, +v: nanobend.Val, +at: Nat, +r: exec.Read, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.send(e, v), exec.Exec.send(Exec.load(e, at, r), laws.Read.load(v, at, r)), at, r):
  Comm.send_of(e, exec.Val.parts(2n, v), exec.Val.parts(2n, laws.Read.load(v, at, r)), at, r, hc, Load.parts(2n, v, at, r))

# Steps
# -----

def Comm.actn(
  actn: nanobend.Val, +e: exec.Exec, way: Nat, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}
) -> Comm(exec.Exec.actn(actn, e, way), exec.Exec.actn(laws.Read.load(actn, at, r), Exec.load(e, at, r), way), at, r):
  match actn way:
    case nanobend.VInj{c, False{}, +v} 0n:
      Comm.defn(e, v, at, r)
    case nanobend.VInj{c, False{}, +v} 1n:
      Comm.inst(e, v, at, r, eng, hc)
    case nanobend.VInj{c, False{}, +v} 2n:
      Comm.send(e, v, at, r, hc)
    case nanobend.VInj{c, True{}, +v} 2n:
      Comm.hash(e, v, at, r)
    case nanobend.VInj{c, True{}, v} 0n:
      Comm.actn(v, e, 1n, at, r, eng, hc)
    case nanobend.VInj{c, True{}, v} 1n:
      Comm.actn(v, e, 2n, at, r, eng, hc)
    case nanobend.VInj{c, True{}, v} 3n+w:
      Comm.actn(v, e, 4n+w, at, r, eng, hc)
    case nanobend.VInj{c, False{}, v} 3n+w:
      Comm.why("no such action", at, r)
    case nanobend.VFar{b, t} way:
      u => Empty.absurd({exec.Exec.actn(laws.Read.load(nanobend.VFar{b, t}, at, r), Exec.load(e, at, r), way) == Fail{exec.Lack{b, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case nanobend.VTup{c, a, b} way:
      Comm.why("no such action", at, r)
    case nanobend.VNum{x} way:
      Comm.why("no such action", at, r)
    case nanobend.VOne{} way:
      Comm.why("no such action", at, r)
    case nanobend.VRow{n, bits, a} way:
      Comm.why("no such action", at, r)

def Load.call_keep(w: List<&2, exec.Call>, -stat: nanobend.Val, +at: Nat, +r: exec.Read) ->
  {exec.Call.keep(Calls.load(w, at, r), laws.Read.load(stat, at, r)) == Calls.load(exec.Call.keep(w, stat), at, r) : List<&2, exec.Call>}:
  match w:
    case exec.Call{self, from, n, coin, s} <> rest:
      {==}
    case Nil{}:
      {==}

def Load.keep(+e: exec.Exec, +stat: nanobend.Val, +at: Nat, +r: exec.Read) ->
  {exec.Exec.keep(Exec.load(e, at, r), laws.Read.load(stat, at, r)) == Exec.load(exec.Exec.keep(e, stat), at, r) : exec.Exec}:
  -L = List<&2, exec.Call>
  %Equal.sym(L, exec.Exec.calls(Exec.load(e, at, r)), Calls.load(exec.Exec.calls(e), at, r), Load.calls(e, at, r)) :
    {exec.Exec.wait(Exec.load(e, at, r), exec.Call.keep(_, laws.Read.load(stat, at, r))) == Exec.load(exec.Exec.keep(e, stat), at, r) : exec.Exec}
  %Equal.sym(L, exec.Call.keep(Calls.load(exec.Exec.calls(e), at, r), laws.Read.load(stat, at, r)), Calls.load(exec.Call.keep(exec.Exec.calls(e), stat), at, r), Load.call_keep(exec.Exec.calls(e), stat, at, r)) :
    {exec.Exec.wait(Exec.load(e, at, r), _) == Exec.load(exec.Exec.keep(e, stat), at, r) : exec.Exec}
  Load.wait(e, exec.Call.keep(exec.Exec.calls(e), stat), at, r)

def Eng.twice(+at: Nat, +r: exec.Read, +eng: {laws.Read.kept(r) == True{} : Bool}, -P: Type, k: {laws.Read.kept(r) == True{} : Bool} -> {laws.Read.kept(r) == True{} : Bool} -> P) -> P:
  k(eng, eng)

def Comm.step_exec(+e: exec.Exec, +actn: nanobend.Val, +stat: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.step.exec(e, actn, stat), exec.Exec.step.exec(Exec.load(e, at, r), laws.Read.load(actn, at, r), laws.Read.load(stat, at, r)), at, r):
  -X = exec.Exec
  +k = exec.Exec.keep(e, stat)
  %Equal.sym(X, exec.Exec.keep(Exec.load(e, at, r), laws.Read.load(stat, at, r)), Exec.load(k, at, r), Load.keep(e, stat, at, r)) :
    Comm(exec.Exec.step.exec(e, actn, stat),
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.actn(laws.Read.load(actn, at, r), _, 0n), x => exec.Exec.call(x, exec.ThenCall{})), at, r)
  Eng.twice(at, r, eng, Comm(exec.Exec.step.exec(e, actn, stat),
      Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.actn(laws.Read.load(actn, at, r), Exec.load(k, at, r), 0n), x => exec.Exec.call(x, exec.ThenCall{})), at, r), e1 => e2 =>
    Comm.bind(exec.Exec.actn(actn, k, 0n), exec.Exec.actn(laws.Read.load(actn, at, r), Exec.load(k, at, r), 0n),
      x => exec.Exec.call(x, exec.ThenCall{}), x => exec.Exec.call(x, exec.ThenCall{}), at, r,
      Comm.actn(actn, k, 0n, at, r, e1, hc),
      x => Comm.call(x, exec.ThenCall{}, at, r, e2)))

def Comm.done_k(+x: exec.Exec, +w: List<&2, exec.Call>, +retr: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, w), retr), exec.ThenCall{}),
    exec.Exec.call(exec.Exec.give(exec.Exec.wait(Exec.load(x, at, r), Calls.load(w, at, r)), laws.Read.load(retr, at, r)), exec.ThenCall{}), at, r):
  -X = exec.Exec
  +y = exec.Exec.wait(x, w)
  %Equal.sym(X, exec.Exec.wait(Exec.load(x, at, r), Calls.load(w, at, r)), Exec.load(y, at, r), Load.wait(x, w, at, r)) :
    Comm(exec.Exec.call(exec.Exec.give(y, retr), exec.ThenCall{}), exec.Exec.call(exec.Exec.give(_, laws.Read.load(retr, at, r)), exec.ThenCall{}), at, r)
  %Equal.sym(X, exec.Exec.give(Exec.load(y, at, r), laws.Read.load(retr, at, r)), Exec.load(exec.Exec.give(y, retr), at, r), Load.give(y, retr, at, r)) :
    Comm(exec.Exec.call(exec.Exec.give(y, retr), exec.ThenCall{}), exec.Exec.call(_, exec.ThenCall{}), at, r)
  Comm.call(exec.Exec.give(y, retr), exec.ThenCall{}, at, r, eng)

def Comm.done_go(+e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val, wait: List<&2, exec.Call>, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.done.go(e, stat, retr, wait), exec.Exec.done.go(Exec.load(e, at, r), laws.Read.load(stat, at, r), laws.Read.load(retr, at, r), Calls.load(wait, at, r)), at, r):
  match wait:
    case exec.Call{+self, from, +n, +coin, s} <> exec.Call{+s2, +f2, +n2, +co2, +st2} <> +w2:
      Comm.bind(exec.Exec.put(e, self, state.Cont{coin, n, stat}), exec.Exec.put(Exec.load(e, at, r), self, laws.Entry.load(state.Cont{coin, n, stat}, at, r)),
        x => exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, exec.Call{s2, f2, n2, co2, st2} <> w2), retr), exec.ThenCall{}),
        x => exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, Calls.load(exec.Call{s2, f2, n2, co2, st2} <> w2, at, r)), laws.Read.load(retr, at, r)), exec.ThenCall{}), at, r,
        Comm.put(e, self, state.Cont{coin, n, stat}, at, r),
        x => Comm.done_k(x, exec.Call{s2, f2, n2, co2, st2} <> w2, retr, at, r, eng))
    case exec.Call{self, from, n, coin, s} <> Nil{}:
      Comm.done(exec.Exec.wait(e, Nil{}), exec.Exec.wait(Exec.load(e, at, r), Nil{}), at, r, Load.wait(e, Nil{}, at, r))
    case Nil{}:
      Comm.done(exec.Exec.wait(e, Nil{}), exec.Exec.wait(Exec.load(e, at, r), Nil{}), at, r, Load.wait(e, Nil{}, at, r))

def Comm.io_done(+e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}) ->
  Comm(exec.Exec.done(e, stat, retr), exec.Exec.done(Exec.load(e, at, r), laws.Read.load(stat, at, r), laws.Read.load(retr, at, r)), at, r):
  %Equal.sym(List<&2, exec.Call>, exec.Exec.calls(Exec.load(e, at, r)), Calls.load(exec.Exec.calls(e), at, r), Load.calls(e, at, r)) :
    Comm(exec.Exec.done(e, stat, retr), exec.Exec.done.go(Exec.load(e, at, r), laws.Read.load(stat, at, r), laws.Read.load(retr, at, r), _), at, r)
  Comm.done_go(e, stat, retr, exec.Exec.calls(e), at, r, eng)

def Comm.step_go(+e: exec.Exec, io: nanobend.Val, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.step.go(e, io), exec.Exec.step.go(Exec.load(e, at, r), laws.Read.load(io, at, r)), at, r):
  match io:
    case nanobend.VInj{c, True{}, nanobend.VTup{c2, +actn, +stat}}:
      Comm.step_exec(e, actn, stat, at, r, eng, hc)
    case nanobend.VInj{c, False{}, nanobend.VTup{c2, +stat, +retr}}:
      Comm.io_done(e, stat, retr, at, r, eng)
    case nanobend.VInj{c, x, nanobend.VFar{b, t}}:
      u => Empty.absurd({exec.Exec.step.go(Exec.load(e, at, r), laws.Read.load(nanobend.VInj{c, x, nanobend.VFar{b, t}}, at, r)) == Fail{exec.Lack{b, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case nanobend.VInj{c, x, nanobend.VNum{n}}:
      Comm.why("no such IO", at, r)
    case nanobend.VInj{c, x, nanobend.VOne{}}:
      Comm.why("no such IO", at, r)
    case nanobend.VInj{c, x, nanobend.VInj{c2, y, a}}:
      Comm.why("no such IO", at, r)
    case nanobend.VInj{c, x, nanobend.VRow{n, bits, a}}:
      Comm.why("no such IO", at, r)
    case nanobend.VFar{b, t}:
      u => Empty.absurd({exec.Exec.step.go(Exec.load(e, at, r), laws.Read.load(nanobend.VFar{b, t}, at, r)) == Fail{exec.Lack{b, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case nanobend.VTup{c, a, b}:
      Comm.why("no such IO", at, r)
    case nanobend.VNum{n}:
      Comm.why("no such IO", at, r)
    case nanobend.VOne{}:
      Comm.why("no such IO", at, r)
    case nanobend.VRow{n, bits, a}:
      Comm.why("no such IO", at, r)

def Comm.step(+e: exec.Exec, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.step(e), exec.Exec.step(Exec.load(e, at, r)), at, r):
  %Equal.sym(nanobend.Val, exec.Exec.gave(Exec.load(e, at, r)), laws.Read.load(exec.Exec.gave(e), at, r), Load.gave(e, at, r)) :
    Comm(exec.Exec.step(e), exec.Exec.step.go(Exec.load(e, at, r), _), at, r)
  Comm.step_go(e, exec.Exec.gave(e), at, r, eng, hc)

def Comm.loop_done(
  e1: exec.Exec, -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -rest2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -left: Nat, +at: Nat, +r: exec.Read,
  hrest: @x: exec.Exec -> Comm(rest(x), rest2(Exec.load(x, at, r)), at, r)
) -> Comm(exec.Exec.loop.next(Done{e1}, rest, left), exec.Exec.loop.next(Done{Exec.load(e1, at, r)}, rest2, left), at, r):
  match e1:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case Nil{}:
          Comm.done(exec.Exec{book, root, high, heat, code, Nil{}, main, gave, sent}, Exec.load(exec.Exec{book, root, high, heat, code, Nil{}, main, gave, sent}, at, r), at, r, {==})
        case exec.Call{s, f, n, c, st} <> w:
          hrest(exec.Exec{book, root, high, heat, code, exec.Call{s, f, n, c, st} <> w, main, gave, sent})

def Comm.loop_go(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>,
  -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -rest2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>,
  -from: exec.Exec, -from2: exec.Exec, -left: Nat, +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r), hrest: @e: exec.Exec -> Comm(rest(e), rest2(Exec.load(e, at, r)), at, r)
) -> Comm(exec.Exec.loop.go(x, rest, from, left), exec.Exec.loop.go(y, rest2, from2, left), at, r):
  match x:
    case Done{e1}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Done{Exec.load(e1, at, r)}, hx(Unit{})) :
        Comm(exec.Exec.loop.go(Done{e1}, rest, from, left), exec.Exec.loop.go(_, rest2, from2, left), at, r)
      Comm.loop_done(e1, rest, rest2, left, at, r, hrest)
    case Fail{exec.Why{w}}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) :
        Comm(Fail{exec.Why{w}}, exec.Exec.loop.go(_, rest2, from2, left), at, r)
      Comm.why(w, at, r)
    case Fail{exec.Want{a, k}}:
      u => Empty.absurd({exec.Exec.loop.go(y, rest2, from2, left) == Fail{exec.Hold{a, exec.PMap{k, from}, 1n+left}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Lack{a, t}}:
      u => Empty.absurd({exec.Exec.loop.go(y, rest2, from2, left) == Fail{exec.Hold{a, exec.PVal{a, t, from}, 1n+left}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      u => Empty.absurd({exec.Exec.loop.go(y, rest2, from2, left) == Fail{exec.Hold{a, exec.PRun{t, ran, e1, th}, left}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Hold{a, w, tu}}:
      u => Empty.absurd({exec.Exec.loop.go(y, rest2, from2, left) == Fail{exec.Hold{a, w, tu}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Wants{a, k}}:
      u => Empty.absurd({exec.Exec.loop.go(y, rest2, from2, left) == Fail{exec.Wants{a, k}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)

# A body's loop, with a cell read in.
def Comm.loop(turns: Nat, +e: exec.Exec, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.loop(turns, e), exec.Exec.loop(turns, Exec.load(e, at, r)), at, r):
  match turns:
    case 0n:
      Comm.why("out of work", at, r)
    case 1n+(+t):
      Eng.twice(at, r, eng, Comm(exec.Exec.loop(1n+t, e), exec.Exec.loop(1n+t, Exec.load(e, at, r)), at, r), e1 => e2 =>
        Equal.twice(Bool, laws.Val.top_kept(laws.Read.val(r)), True{}, Comm(exec.Exec.loop(1n+t, e), exec.Exec.loop(1n+t, Exec.load(e, at, r)), at, r), hc)(h1 => h2 =>
          Comm.loop_go(exec.Exec.step(e), exec.Exec.step(Exec.load(e, at, r)), x => exec.Exec.loop(t, x), x => exec.Exec.loop(t, x), e, Exec.load(e, at, r), t, at, r,
            Comm.step(e, at, r, e1, h1),
            x => Comm.loop(t, x, at, r, e2, h2))))

def Comm.first(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>,
  -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -rest2: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -turns: Nat, +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r), hrest: @e: exec.Exec -> Comm(rest(e), rest2(Exec.load(e, at, r)), at, r)
) -> Comm(exec.Exec.first(x, rest, turns), exec.Exec.first(y, rest2, turns), at, r):
  match x:
    case Done{e1}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Done{Exec.load(e1, at, r)}, hx(Unit{})) :
        Comm(rest(e1), exec.Exec.first(_, rest2, turns), at, r)
      hrest(e1)
    case Fail{exec.Why{w}}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) :
        Comm(Fail{exec.Why{w}}, exec.Exec.first(_, rest2, turns), at, r)
      Comm.why(w, at, r)
    case Fail{exec.Want{a, k}}:
      u => Empty.absurd({exec.Exec.first(y, rest2, turns) == Fail{exec.Want{a, k}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Lack{a, t}}:
      u => Empty.absurd({exec.Exec.first(y, rest2, turns) == Fail{exec.Lack{a, t}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      u => Empty.absurd({exec.Exec.first(y, rest2, turns) == Fail{exec.Hold{a, exec.PRun{t, ran, e1, th}, turns}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Hold{a, w, tu}}:
      u => Empty.absurd({exec.Exec.first(y, rest2, turns) == Fail{exec.Hold{a, w, tu}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)
    case Fail{exec.Wants{a, k}}:
      u => Empty.absurd({exec.Exec.first(y, rest2, turns) == Fail{exec.Wants{a, k}} : Result<&2, &2, exec.Stop, exec.Exec>}, u)

def Comm.run_k(+x: exec.Exec, +turns: Nat, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns),
    exec.Exec.first(exec.Exec.call(Exec.load(x, at, r), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, r):
  Eng.twice(at, r, eng, Comm(exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns),
    exec.Exec.first(exec.Exec.call(Exec.load(x, at, r), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, r), e1 => e2 =>
    Comm.first(exec.Exec.call(x, exec.ThenFirst{}), exec.Exec.call(Exec.load(x, at, r), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), y => exec.Exec.loop(turns, y), turns, at, r,
      Comm.call(x, exec.ThenFirst{}, at, r, e1),
      y => Comm.loop(turns, y, at, r, e2, hc)))

# A Tx's body run (its fee's walks paid, the first call, the loop), with a cell read in.
def Comm.tx_run(+e: exec.Exec, +owed: Nat, +turns: Nat, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}) ->
  Comm(exec.Tx.apply.run(e, owed, turns), exec.Tx.apply.run(Exec.load(e, at, r), owed, turns), at, r):
  Comm.bind(exec.Exec.pay(e, owed), exec.Exec.pay(Exec.load(e, at, r), owed),
    x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns),
    x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, r,
    Comm.pay(e, owed, at, r),
    x => Comm.run_k(x, turns, at, r, eng, hc))

# What a body's run can give: an Exec, a failure, or a wait the Tx makes Wants;
# never a stop for a cell that the Tx would take for a failure.
def RunOk(x: Result<&2, &2, exec.Stop, exec.Exec>) -> Type:
  match x:
    case Done{e}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{exec.Hold{a, w, t}}:
      Unit
    case Fail{exec.Wants{a, k}}:
      Unit
    case Fail{s}:
      Empty

def CallOk(x: Result<&2, &2, exec.Stop, exec.Exec>) -> Type:
  match x:
    case Done{e}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit
    case Fail{s}:
      Empty

def Ok.run_go(-e: exec.Exec, x: Result<&2, &2, nanobend.Ran, nanobend.Run>, -then: exec.Then) -> CallOk(exec.Exec.run.go(e, x, then)):
  match x:
    case Done{nanobend.Run{g, h}}:
      Unit{}
    case Fail{nanobend.Miss{a, t, s, ks, mg, mf}}:
      Unit{}
    case Fail{nanobend.End{w}}:
      Unit{}
    case Fail{nanobend.Has{v, h}}:
      Unit{}
    case Fail{nanobend.Tired{s, ks}}:
      Unit{}

def Ok.after_first(x: Result<&2, &2, exec.Stop, exec.Exec>, h: CallOk(x)) ->
  CallOk(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, x, e => Done{exec.Exec.call.end(e)})):
  match x:
    case Done{e}:
      Unit{}
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      h
    case Fail{exec.Lack{a, t}}:
      h
    case Fail{exec.Hold{a, w, tu}}:
      h
    case Fail{exec.Wants{a, k}}:
      h

def PayOk(x: Result<&2, &2, exec.Stop, exec.Exec>) -> Type:
  match x:
    case Done{e}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{s}:
      Empty

def PayOk.pay(e: exec.Exec, +k: Nat) -> PayOk(exec.Exec.pay(e, k)):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      +left = nanobend.Heat.left(heat)
      -e = {exec.Exec{book, root, high, heat, code, wait, main, gave, sent} : exec.Exec}
      Pick.both(Result<&2, &2, exec.Stop, exec.Exec>, Nat.is_le(k, left), Done{exec.Exec.left(e, Nat.sub(left, k))}, Fail{exec.Why{"out of work"}}, q => PayOk(q), Unit{}, Unit{})

def Ok.bind_pay(
  x: Result<&2, &2, exec.Stop, exec.Exec>, -k: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -P: Result<&2, &2, exec.Stop, exec.Exec> -> Type,
  pw: @w: String -> P(Fail{exec.Why{w}}),
  hx: PayOk(x), hk: @e: exec.Exec -> P(k(e))
) -> P(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, x, k)):
  match x:
    case Done{e}:
      hk(e)
    case Fail{exec.Why{w}}:
      pw(w)
    case Fail{exec.Want{a, k1}}:
      Empty.absurd(P(Fail{exec.Want{a, k1}}), hx)
    case Fail{exec.Lack{a, t}}:
      Empty.absurd(P(Fail{exec.Lack{a, t}}), hx)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Empty.absurd(P(Fail{exec.Stall{a, t, ran, e1, th}}), hx)
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(P(Fail{exec.Hold{a, w, tu}}), hx)
    case Fail{exec.Wants{a, k1}}:
      Empty.absurd(P(Fail{exec.Wants{a, k1}}), hx)

def Ok.call_k(+x: exec.Exec) -> CallOk(exec.Exec.after(exec.Exec.call.go(x, exec.ThenFirst{}), exec.ThenFirst{})):
  Ok.after_first(exec.Exec.call.go(x, exec.ThenFirst{}),
    Ok.run_go(exec.Exec.born(x, exec.CALL_CELLS()), nanobend.Fun.call(exec.Exec.call.code(x), exec.Exec.call.arg(x), exec.Exec.heat(exec.Exec.born(x, exec.CALL_CELLS()))), exec.ThenFirst{}))

def Ok.call_first(+e: exec.Exec) -> CallOk(exec.Exec.call(e, exec.ThenFirst{})):
  Ok.bind_pay(exec.Exec.pay(e, exec.WORK_CALL()), x => exec.Exec.after(exec.Exec.call.go(x, exec.ThenFirst{}), exec.ThenFirst{}), q => CallOk(q),
    w => Unit{}, PayOk.pay(e, exec.WORK_CALL()),
    x => Ok.call_k(x))

def Ok.loop_done(e1: exec.Exec, -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -left: Nat, hrest: @x: exec.Exec -> RunOk(rest(x))) ->
  RunOk(exec.Exec.loop.next(Done{e1}, rest, left)):
  match e1:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case Nil{}:
          Unit{}
        case c <> w:
          hrest(exec.Exec{book, root, high, heat, code, c <> w, main, gave, sent})

def Ok.loop_go(x: Result<&2, &2, exec.Stop, exec.Exec>, -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -from: exec.Exec, -left: Nat,
  hrest: @e: exec.Exec -> RunOk(rest(e))
) -> RunOk(exec.Exec.loop.go(x, rest, from, left)):
  match x:
    case Done{e1}:
      Ok.loop_done(e1, rest, left, hrest)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, tu}}:
      Unit{}
    case Fail{exec.Wants{a, k}}:
      Unit{}

def Ok.loop(turns: Nat, +e: exec.Exec) -> RunOk(exec.Exec.loop(turns, e)):
  match turns:
    case 0n:
      Unit{}
    case 1n+(+t):
      Ok.loop_go(exec.Exec.step(e), x => exec.Exec.loop(t, x), e, t, x => Ok.loop(t, x))

def Ok.first(x: Result<&2, &2, exec.Stop, exec.Exec>, -rest: exec.Exec -> Result<&2, &2, exec.Stop, exec.Exec>, -turns: Nat, hx: CallOk(x), hrest: @e: exec.Exec -> RunOk(rest(e))) ->
  RunOk(exec.Exec.first(x, rest, turns)):
  match x:
    case Done{e1}:
      hrest(e1)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      hx
    case Fail{exec.Lack{a, t}}:
      hx
    case Fail{exec.Hold{a, w, tu}}:
      Unit{}
    case Fail{exec.Wants{a, k}}:
      Unit{}

def Ok.run_k(+x: exec.Exec, +turns: Nat) -> RunOk(exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns)):
  Ok.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns, Ok.call_first(x), y => Ok.loop(turns, y))

# A body's run never gives a stop for a cell that its Tx would take as a failure.
def Ok.run(+e: exec.Exec, +owed: Nat, +turns: Nat) -> RunOk(exec.Tx.apply.run(e, owed, turns)):
  Ok.bind_pay(exec.Exec.pay(e, owed), x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), q => RunOk(q),
    w => Unit{}, PayOk.pay(e, owed),
    x => Ok.run_k(x, turns))

# Tx
# --

def TRes.load(x: Result<&2, &2, exec.Stop, exec.Land>, +at: Nat, +r: exec.Read) -> Result<&2, &2, exec.Stop, exec.Land>:
  match x:
    case Done{l}:
      Done{laws.Land.load(l, at, r)}
    case Fail{s}:
      Fail{s}

def TRes.ends(x: Result<&2, &2, exec.Stop, exec.Land>) -> Type:
  match x:
    case Done{l}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{s}:
      Empty

def TComm(x: Result<&2, &2, exec.Stop, exec.Land>, y: Result<&2, &2, exec.Stop, exec.Land>, +at: Nat, +r: exec.Read) -> Type:
  TRes.ends(x) -> {y == TRes.load(x, at, r) : Result<&2, &2, exec.Stop, exec.Land>}

def TComm.done(-l: exec.Land, -l2: exec.Land, +at: Nat, +r: exec.Read, h: {l2 == laws.Land.load(l, at, r) : exec.Land}) -> TComm(Done{l}, Done{l2}, at, r):
  u => Equal.cong(exec.Land, Result<&2, &2, exec.Stop, exec.Land>, x => Done{x}, l2, laws.Land.load(l, at, r), h)

def Load.tx_kept(+book: vm.Vm, -why: String, g: state.Grown, +at: Nat, +r: exec.Read) ->
  {exec.Tx.apply.kept(book, why, Grown.load(g, at, r)) == laws.Land.load(exec.Tx.apply.kept(book, why, g), at, r) : exec.Land}:
  match g:
    case state.Grown{t, end}:
      {==}

# A Tx's failure with its fee's set, with a cell read in.
def Load.tx_fail(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, -why: String, +at: Nat, +r: exec.Read,
  hr: {laws.Read.kept(r) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> {exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, why) == laws.Land.load(exec.Tx.apply.fail(book, root, from, state.User{key, coin}, why), at, r) : exec.Land}:
  -L = exec.Land
  +set = state.State.set(root, from, state.User{key, coin})
  +fill = vm.Vm.fill(book)
  %Equal.sym(state.Tree, state.State.set(laws.Tree.load_all(root, at, r), from, laws.Entry.load(state.User{key, coin}, at, r)), laws.Tree.load_all(set, at, r), Load.set(root, from, state.User{key, coin}, at, r)(hw)) :
    {exec.Tx.apply.kept(book, why, state.Tree.kept(_, fill)) == laws.Land.load(exec.Tx.apply.kept(book, why, state.Tree.kept(set, fill)), at, r) : L}
  %Equal.sym(state.Grown, state.Tree.kept(laws.Tree.load_all(set, at, r), fill), Grown.load(state.Tree.kept(set, fill), at, r), Load.tree_kept(set, fill, at, r, hr)) :
    {exec.Tx.apply.kept(book, why, _) == laws.Land.load(exec.Tx.apply.kept(book, why, state.Tree.kept(set, fill)), at, r) : L}
  Load.tx_kept(book, why, state.Tree.kept(set, fill), at, r)

def Load.sized(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +next: vm.Vm, +room: Nat, +code: Nat, +work: Nat, g: state.Grown,
  +at: Nat, +r: exec.Read, hr: {laws.Read.kept(r) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> {exec.Tx.apply.sized(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, next, room, code, work, Grown.load(g, at, r))
  == laws.Land.load(exec.Tx.apply.sized(book, root, from, state.User{key, coin}, next, room, code, work, g), at, r) : exec.Land}:
  match g:
    case state.Grown{tree, +end}:
      -L = exec.Land
      +wrote = Nat.sub(end, vm.Vm.fill(book))
      Bool.case(
        Nat.is_le(code, room) && Nat.is_le(wrote, Nat.sub(room, code)),
        q => {word.Bool.if(L, q, u => exec.Land{vm.Vm.fill.put(next, end), laws.Tree.load_all(tree, at, r), "", work}, u => exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, "out of size"))
          == laws.Land.load(word.Bool.if(L, q, u => exec.Land{vm.Vm.fill.put(next, end), tree, "", work}, u => exec.Tx.apply.fail(book, root, from, state.User{key, coin}, "out of size")), at, r) : L},
        e => {==},
        e => Load.tx_fail(book, root, from, key, coin, "out of size", at, r, hr, hw)
      )

# A Tx's end after its body's run, with a cell read in.
def TComm.end(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +room: Nat,
  x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +r: exec.Read,
  hx: Comm(x, y, at, r), hok: RunOk(x),
  hr: {laws.Read.kept(r) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, x), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y), at, r):
  match x:
    case Done{exec.Exec{+next, +tree, high, +heat, +code, wait, fun, gave, sent}}:
      -X = exec.Exec
      -R = Result<&2, &2, exec.Stop, exec.Exec>
      -e1 = {exec.Exec{next, tree, high, heat, code, wait, fun, gave, sent} : X}
      +fill = vm.Vm.fill(next)
      +work = nanobend.Heat.left(heat)
      %Equal.sym(R, y, Done{Exec.load(e1, at, r)}, hx(Unit{})) :
        TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, Done{e1}), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, _), at, r)
      Equal.twice(Bool, laws.Read.kept(r), True{}, TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, Done{e1}), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, Done{Exec.load(e1, at, r)}), at, r), hr)(h1 => h2 =>
        %Equal.sym(state.Grown, state.Tree.kept(laws.Tree.load_all(tree, at, r), fill), Grown.load(state.Tree.kept(tree, fill), at, r), Load.tree_kept(tree, fill, at, r, h1)) :
          TComm(Done{exec.Tx.apply.sized(book, root, from, state.User{key, coin}, next, room, code, work, state.Tree.kept(tree, fill))},
            Done{exec.Tx.apply.sized(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, next, room, code, work, _)}, at, r)
        TComm.done(exec.Tx.apply.sized(book, root, from, state.User{key, coin}, next, room, code, work, state.Tree.kept(tree, fill)),
          exec.Tx.apply.sized(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, next, room, code, work, Grown.load(state.Tree.kept(tree, fill), at, r)), at, r,
          Load.sized(book, root, from, key, coin, next, room, code, work, state.Tree.kept(tree, fill), at, r, h2, hw)))
    case Fail{exec.Why{w}}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, y, Fail{exec.Why{w}}, hx(Unit{})) :
        TComm(Done{exec.Tx.apply.fail(book, root, from, state.User{key, coin}, w)}, exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, _), at, r)
      TComm.done(exec.Tx.apply.fail(book, root, from, state.User{key, coin}, w), exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, w), at, r,
        Load.tx_fail(book, root, from, key, coin, w, at, r, hr, hw))
    case Fail{exec.Hold{a, w, tu}}:
      u => Empty.absurd({exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y) == Fail{exec.Wants{a, exec.Rest{book, root, from, state.User{key, coin}, room, w, tu}}} : Result<&2, &2, exec.Stop, exec.Land>}, u)
    case Fail{exec.Wants{a, k}}:
      u => Empty.absurd({exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y) == Fail{exec.Wants{a, k}} : Result<&2, &2, exec.Stop, exec.Land>}, u)
    case Fail{exec.Want{a, k}}:
      Empty.absurd(TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, Fail{exec.Want{a, k}}), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y), at, r), hok)
    case Fail{exec.Lack{a, t}}:
      Empty.absurd(TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, Fail{exec.Lack{a, t}}), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y), at, r), hok)
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Empty.absurd(TComm(exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, Fail{exec.Stall{a, t, ran, e1, th}}), exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, y), at, r), hok)

def TComm.reached_go(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +room: Nat, +e: exec.Exec, +owed: Nat, +turns: Nat, main: Bool,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, main,
    u => exec.Tx.apply.end(book, root, from, state.User{key, coin}, room, exec.Tx.apply.run(e, owed, turns)),
    u => Done{exec.Tx.apply.fail(book, root, from, state.User{key, coin}, "body: its last definition is not a main")}),
  word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, main,
    u => exec.Tx.apply.end(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, room, exec.Tx.apply.run(Exec.load(e, at, r), owed, turns)),
    u => Done{exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, "body: its last definition is not a main")}), at, r):
  match main:
    case True{}:
      TComm.end(book, root, from, key, coin, room, exec.Tx.apply.run(e, owed, turns), exec.Tx.apply.run(Exec.load(e, at, r), owed, turns), at, r,
        Comm.tx_run(e, owed, turns, at, r, eng, hc), Ok.run(e, owed, turns), hr, hw)
    case False{}:
      TComm.done(exec.Tx.apply.fail(book, root, from, state.User{key, coin}, "body: its last definition is not a main"),
        exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, "body: its last definition is not a main"), at, r,
        Load.tx_fail(book, root, from, key, coin, "body: its last definition is not a main", at, r, hr, hw))

def TComm.reached(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +paid: state.Tree, +owed: Nat, +born: Nat, +seen: nanobend.Seen,
  +high: word.U64, +work: Nat, +room: Nat, body: nanobend.Body,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.reached(book, exec.Paid{root, from, state.User{key, coin}, paid, owed, born, seen}, high, work, room, body),
  exec.Tx.apply.reached(book, exec.Paid{laws.Tree.load_all(root, at, r), from, state.User{key, coin}, laws.Tree.load_all(paid, at, r), owed, born, seen}, high, work, room, body), at, r):
  match body:
    case nanobend.Body{b, None{}}:
      TComm.done(exec.Tx.apply.fail(book, root, from, state.User{key, coin}, "body: its last definition is not a main"),
        exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, "body: its last definition is not a main"), at, r,
        Load.tx_fail(book, root, from, key, coin, "body: its last definition is not a main", at, r, hr, hw))
    case nanobend.Body{+b, Some{+last}}:
      +next = vm.Vm.body(book, b)
      +main = exec.Tx.apply.main(b, vm.Def.main(b, last))
      +zero = word.U64.zero()
      +stat = nanobend.Val.sign(nanobend.VOne{}, False{})
      +wait = {[exec.Call{from, from, zero, zero, stat}] : List<&2, exec.Call>}
      +turns = Nat.add(2n, Nat.div(work, exec.WORK_CALL()))
      +fun = nanobend.Def.fun(last)
      +none = vm.Data.val([], 0n)
      +heat = nanobend.Heat.hand(nanobend.Heat.new(work, seen), born)
      +e = {exec.Exec{next, paid, high, heat, 0n, wait, fun, none, zero} : exec.Exec}
      TComm.reached_go(book, root, from, key, coin, room, e, owed, turns, main, at, r, eng, hr, hc, hw)

def TComm.body(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +paid: state.Tree, +owed: Nat, +born: Nat, +seen: nanobend.Seen,
  +high: word.U64, +work: Nat, +room: Nat, load: Result<&2, &2, String, nanobend.Body>,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.body(book, exec.Paid{root, from, state.User{key, coin}, paid, owed, born, seen}, high, work, room, load),
  exec.Tx.apply.body(book, exec.Paid{laws.Tree.load_all(root, at, r), from, state.User{key, coin}, laws.Tree.load_all(paid, at, r), owed, born, seen}, high, work, room, load), at, r):
  match load:
    case Fail{why}:
      TComm.done(exec.Tx.apply.fail(book, root, from, state.User{key, coin}, String.append("body: ", why)),
        exec.Tx.apply.fail(book, laws.Tree.load_all(root, at, r), from, state.User{key, coin}, String.append("body: ", why)), at, r,
        Load.tx_fail(book, root, from, key, coin, String.append("body: ", why), at, r, hr, hw))
    case Done{nanobend.Body{+b, +last}}:
      TComm.reached(book, root, from, key, coin, paid, owed, born, seen, high, work, room, nanobend.Body{b, last}, at, r, eng, hr, hc, hw)

def TComm.toll(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +key: hash.Hash, +coin: word.U64, +paid: state.Tree, +nodes: Nat, +born: Nat, toll: nanobend.Toll,
  +high: word.U64, +work: Nat, +room: Nat, load: Result<&2, &2, String, nanobend.Body>,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, state.User{key, coin}, paid, nodes, born, toll), high, work, room, load),
  exec.Tx.apply.body(book, exec.Tx.apply.put(laws.Tree.load_all(root, at, r), from, state.User{key, coin}, laws.Tree.load_all(paid, at, r), nodes, born, toll), high, work, room, load), at, r):
  match toll:
    case nanobend.Toll{+w, +seen}:
      TComm.body(book, root, from, key, coin, paid, Nat.add(w, nodes), born, seen, high, work, room, load, at, r, eng, hr, hc, hw)

def TComm.paid(
  +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +next: hash.Hash, +fees: word.U64, -w0: word.U64, +size: word.U64, +salt: word.U64, +body: bytes.Bytes, +sign: sign.Sign, +name: hash.Hash,
  +high: word.U64, +coin: word.U64, +work: Nat, +room: Nat, +seen: nanobend.Seen,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
  exec.Tx.apply.paid(book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r):
  +left = word.U64.sub(coin, fees)
  +user = {state.User{next, left} : state.Entry}
  +lr = laws.Tree.load_all(root, at, r)
  +paid = state.State.set(root, from, user)
  +nodes = exec.Walk.work(state.State.set.met(root, from), state.State.set.hashed(root, from))
  +born = state.State.set.cells(root, from, user)
  +reads = state.State.set.reads(root, from)
  +load = nanobend.Book.body(vm.Vm.book(book), exec.Bytes.text(body))
  -M = Maybe<&2, Nat>
  Equal.twice(M, state.Tree.wants(root, state.Hash.key(from)), None{}, TComm(
    exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
    exec.Tx.apply.paid(book, lr, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r), hw)(h1 => h2 =>
  Equal.twice(M, state.Tree.wants(root, state.Hash.key(from)), None{}, TComm(
    exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
    exec.Tx.apply.paid(book, lr, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r), h2)(h2 => h3 =>
  Equal.twice(M, state.Tree.wants(root, state.Hash.key(from)), None{}, TComm(
    exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
    exec.Tx.apply.paid(book, lr, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r), h3)(h3 => h4 =>
  Equal.twice(M, state.Tree.wants(root, state.Hash.key(from)), None{}, TComm(
    exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
    exec.Tx.apply.paid(book, lr, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r), h4)(h4 => h5 =>
  Equal.twice(M, state.Tree.wants(root, state.Hash.key(from)), None{}, TComm(
    exec.Tx.apply.paid(book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen),
    exec.Tx.apply.paid(book, lr, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, coin, work, room, seen), at, r), h5)(h5 => h6 =>
    %Equal.sym(state.Tree, state.State.set(lr, from, user), laws.Tree.load_all(paid, at, r), Load.set(root, from, user, at, r)(h1)) :
      TComm(exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, user, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n)), high, work, room, load),
        exec.Tx.apply.body(book, exec.Tx.apply.put(lr, from, user, _,
          exec.Walk.work(state.State.set.met(lr, from), state.State.set.hashed(lr, from)), state.State.set.cells(lr, from, user), nanobend.Seen.reads(state.State.set.reads(lr, from), seen, 0n)), high, work, room, load), at, r)
    %Equal.sym(Nat, state.State.set.met(lr, from), state.State.set.met(root, from), Load.set_met_all(root, from, at, r)(h2)) :
      TComm(exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, user, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n)), high, work, room, load),
        exec.Tx.apply.body(book, exec.Tx.apply.put(lr, from, user, laws.Tree.load_all(paid, at, r),
          exec.Walk.work(_, state.State.set.hashed(lr, from)), state.State.set.cells(lr, from, user), nanobend.Seen.reads(state.State.set.reads(lr, from), seen, 0n)), high, work, room, load), at, r)
    %Equal.sym(Nat, state.State.set.hashed(lr, from), state.State.set.hashed(root, from), Load.keys(root, state.Hash.key(from), from, at, r)(h3)) :
      TComm(exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, user, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n)), high, work, room, load),
        exec.Tx.apply.body(book, exec.Tx.apply.put(lr, from, user, laws.Tree.load_all(paid, at, r),
          exec.Walk.work(state.State.set.met(root, from), _), state.State.set.cells(lr, from, user), nanobend.Seen.reads(state.State.set.reads(lr, from), seen, 0n)), high, work, room, load), at, r)
    %Equal.sym(Nat, state.State.set.cells(lr, from, user), born, Load.set_cells(root, from, user, at, r)(h4)) :
      TComm(exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, user, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n)), high, work, room, load),
        exec.Tx.apply.body(book, exec.Tx.apply.put(lr, from, user, laws.Tree.load_all(paid, at, r),
          nodes, _, nanobend.Seen.reads(state.State.set.reads(lr, from), seen, 0n)), high, work, room, load), at, r)
    %Equal.sym(List<&2, Nat>, state.State.set.reads(lr, from), reads, Load.set_reads_all(root, from, at, r)(h5)) :
      TComm(exec.Tx.apply.body(book, exec.Tx.apply.put(root, from, user, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n)), high, work, room, load),
        exec.Tx.apply.body(book, exec.Tx.apply.put(lr, from, user, laws.Tree.load_all(paid, at, r),
          nodes, born, nanobend.Seen.reads(_, seen, 0n)), high, work, room, load), at, r)
    TComm.toll(book, root, from, next, left, paid, nodes, born, nanobend.Seen.reads(reads, seen, 0n), high, work, room, load, at, r, eng, hr, hc, h6))))))

def TComm.why(-w: String, +at: Nat, +r: exec.Read) -> TComm(Fail{exec.Why{w}}, Fail{exec.Why{w}}, at, r):
  u => {==}

def TComm.if(
  c: Bool, -x: Unit -> Result<&2, &2, exec.Stop, exec.Land>, -y: Unit -> Result<&2, &2, exec.Stop, exec.Land>,
  -x2: Unit -> Result<&2, &2, exec.Stop, exec.Land>, -y2: Unit -> Result<&2, &2, exec.Stop, exec.Land>, +at: Nat, +r: exec.Read,
  hx: TComm(x(Unit{}), x2(Unit{}), at, r), hy: TComm(y(Unit{}), y2(Unit{}), at, r)
) -> TComm(word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, c, x, y), word.Bool.if(Result<&2, &2, exec.Stop, exec.Land>, c, x2, y2), at, r):
  match c:
    case True{}:
      hx
    case False{}:
      hy

def TComm.go(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +next: hash.Hash, +fees: word.U64, +w0: word.U64, +size: word.U64, +salt: word.U64, +body: bytes.Bytes, +sign: sign.Sign, +name: hash.Hash,
  +high: word.U64, m: Maybe<&2, state.Entry>, +nodes: Nat, toll: nanobend.Toll,
  +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.go(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, m, nodes, toll),
  exec.Tx.apply.go(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, Entry.mload(m, at, r), nodes, toll), at, r):
  match m toll:
    case Some{state.User{+key, +coin}} nanobend.Toll{+owed, +seen}:
      -LR = Result<&2, &2, exec.Stop, exec.Land>
      +t = {tx.Tx{from, next, fees, w0, size, salt, body, sign, name} : tx.Tx}
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = exec.Tx.room(size, bytes)
      +work = word.U64.size(w0)
      +owed = Nat.add(owed, exec.Walk.work(nodes, 1n))
      +least = Nat.is_lt(work, exec.LEAST_WORK()) || Nat.is_lt(room, exec.LEAST_ROOM())
      +unpaid = Nat.is_lt(work, owed)
      +left = Nat.sub(work, owed)
      +lr = laws.Tree.load_all(root, at, r)
      TComm.if(unpaid || word.U64.is_lt(coin, fees),
        u => Fail{exec.Why{Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")}},
        u => word.Bool.if(LR, least, u => Fail{exec.Why{"the work or the size is under a Tx's least"}},
          u => word.Bool.if(LR, tx.Tx.signed(net, t, key), u => exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}})),
        u => Fail{exec.Why{Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee")}},
        u => word.Bool.if(LR, least, u => Fail{exec.Why{"the work or the size is under a Tx's least"}},
          u => word.Bool.if(LR, tx.Tx.signed(net, t, key), u => exec.Tx.apply.paid(book, lr, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}})),
        at, r,
        TComm.why(Bool.pick(String, unpaid, "the work does not pay its account's walk", "the account cannot pay the fee"), at, r),
        TComm.if(least,
          u => Fail{exec.Why{"the work or the size is under a Tx's least"}},
          u => word.Bool.if(LR, tx.Tx.signed(net, t, key), u => exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}}),
          u => Fail{exec.Why{"the work or the size is under a Tx's least"}},
          u => word.Bool.if(LR, tx.Tx.signed(net, t, key), u => exec.Tx.apply.paid(book, lr, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}}),
          at, r,
          TComm.why("the work or the size is under a Tx's least", at, r),
          TComm.if(tx.Tx.signed(net, t, key),
            u => exec.Tx.apply.paid(book, root, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}},
            u => exec.Tx.apply.paid(book, lr, t, high, coin, left, room, seen), u => Fail{exec.Why{"the signature is not of the account's key"}},
            at, r,
            TComm.paid(book, root, from, next, fees, w0, size, salt, body, sign, name, high, coin, left, room, seen, at, r, eng, hr, hc, hw),
            TComm.why("the signature is not of the account's key", at, r))))
    case Some{state.Cont{a, b, c}} toll:
      TComm.why("the account cannot pay the fee", at, r)
    case Some{state.Busy{}} toll:
      TComm.why("the account cannot pay the fee", at, r)
    case None{} toll:
      TComm.why("the account cannot pay the fee", at, r)

def TComm.at_none(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +next: hash.Hash, +fees: word.U64, +w0: word.U64, +size: word.U64, +salt: word.U64, +body: bytes.Bytes, +sign: sign.Sign, +name: hash.Hash,
  +high: word.U64, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, hw: {state.Tree.wants(root, state.Hash.key(from)) == None{} : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.at(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, state.Hash.key(from), None{}),
  exec.Tx.apply.at(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, state.Hash.key(from), None{}), at, r):
  +key = state.Hash.key(from)
  +lr = laws.Tree.load_all(root, at, r)
  +t = {tx.Tx{from, next, fees, w0, size, salt, body, sign, name} : tx.Tx}
  +m = state.State.get(root, from)
  +nodes = state.State.get.met(root, from)
  +reads = state.State.get.reads(root, from)
  -M = Maybe<&2, Nat>
  Equal.twice(M, state.Tree.wants(root, key), None{}, TComm(exec.Tx.apply.at(net, book, root, t, high, from, key, None{}), exec.Tx.apply.at(net, book, lr, t, high, from, key, None{}), at, r), hw)(h1 => h2 =>
  Equal.twice(M, state.Tree.wants(root, key), None{}, TComm(exec.Tx.apply.at(net, book, root, t, high, from, key, None{}), exec.Tx.apply.at(net, book, lr, t, high, from, key, None{}), at, r), h2)(h2 => h3 =>
  Equal.twice(M, state.Tree.wants(root, key), None{}, TComm(exec.Tx.apply.at(net, book, root, t, high, from, key, None{}), exec.Tx.apply.at(net, book, lr, t, high, from, key, None{}), at, r), h3)(h3 => h4 =>
    %Equal.sym(Nat, state.State.get.met(lr, from), nodes, Load.met(root, key, at, r)(h1)) :
      TComm(exec.Tx.apply.go(net, book, root, t, high, m, nodes, nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)),
        exec.Tx.apply.go(net, book, lr, t, high, state.State.get(lr, from), _, nanobend.Seen.reads(state.State.get.reads(lr, from), nanobend.Seen.none(), 0n)), at, r)
    %Equal.sym(List<&2, Nat>, state.State.get.reads(lr, from), reads, Load.reads(root, key, from, True{}, at, r)(h2)) :
      TComm(exec.Tx.apply.go(net, book, root, t, high, m, nodes, nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)),
        exec.Tx.apply.go(net, book, lr, t, high, state.State.get(lr, from), nodes, nanobend.Seen.reads(_, nanobend.Seen.none(), 0n)), at, r)
    %Equal.sym(Maybe<&2, state.Entry>, state.State.get(lr, from), Entry.mload(m, at, r), Load.get(root, key, from, at, r)(h3)) :
      TComm(exec.Tx.apply.go(net, book, root, t, high, m, nodes, nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)),
        exec.Tx.apply.go(net, book, lr, t, high, _, nodes, nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)), at, r)
    TComm.go(net, book, root, from, next, fees, w0, size, salt, body, sign, name, high, m, nodes, nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n), at, r, eng, hr, hc, h4))))

def TComm.at_w(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +from: hash.Hash, +next: hash.Hash, +fees: word.U64, +w0: word.U64, +size: word.U64, +salt: word.U64, +body: bytes.Bytes, +sign: sign.Sign, +name: hash.Hash,
  +high: word.U64, w: Maybe<&2, Nat>, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}, hc: {laws.Val.top_kept(laws.Read.val(r)) == True{} : Bool}, eqw: {state.Tree.wants(root, state.Hash.key(from)) == w : Maybe<&2, Nat>}
) -> TComm(
  exec.Tx.apply.at(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, state.Hash.key(from), w),
  exec.Tx.apply.at(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, state.Hash.key(from), state.Tree.wants(laws.Tree.load_all(root, at, r), state.Hash.key(from))), at, r):
  match w:
    case None{}:
      +key = state.Hash.key(from)
      -M = Maybe<&2, Nat>
      Equal.twice(M, state.Tree.wants(root, key), None{}, TComm(
        exec.Tx.apply.at(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, key, None{}),
        exec.Tx.apply.at(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, key, state.Tree.wants(laws.Tree.load_all(root, at, r), key)), at, r), eqw)(h1 => h2 =>
        %Equal.sym(M, state.Tree.wants(laws.Tree.load_all(root, at, r), key), None{}, Load.wants(root, key, at, r)(h1)) :
          TComm(exec.Tx.apply.at(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, key, None{}),
            exec.Tx.apply.at(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, key, _), at, r)
        TComm.at_none(net, book, root, from, next, fees, w0, size, salt, body, sign, name, high, at, r, eng, hr, hc, h2))
    case Some{+b}:
      +key = state.Hash.key(from)
      u => Empty.absurd({exec.Tx.apply.at(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, from, key, state.Tree.wants(laws.Tree.load_all(root, at, r), key))
        == Fail{exec.Wants{b, exec.Anew{net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high, key}}} : Result<&2, &2, exec.Stop, exec.Land>}, u)

# far_done for one cell, given engine_far: a Tx that ends on a state with the
# cell `at` on disk ends the same on that state with the cell read in.
def TComm.apply(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, t: tx.Tx, +high: word.U64, +at: Nat, +r: exec.Read, eng: {laws.Read.kept(r) == True{} : Bool},
  hr: {laws.Read.kept(r) == True{} : Bool}
) -> TComm(exec.Tx.apply(net, book, root, t, high), exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high), at, r):
  match t:
    case tx.Tx{+from, +next, +fees, +w0, +size, +salt, +body, +sign, +name}:
      Equal.twice(Bool, laws.Read.kept(r), True{}, TComm(exec.Tx.apply(net, book, root, tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high),
        exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), tx.Tx{from, next, fees, w0, size, salt, body, sign, name}, high), at, r), hr)(h1 => h2 =>
        TComm.at_w(net, book, root, from, next, fees, w0, size, salt, body, sign, name, high, state.Tree.wants(root, state.Hash.key(from)), at, r, eng, h1, Read.kept_val(r)(h2), {==}))

def far_done.go(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +t: tx.Tx, +high: word.U64, +at: Nat, +r: exec.Read, -land: exec.Land, -why: String,
  eng: {laws.Read.kept(r) == True{} : Bool}, hr: {laws.Read.kept(r) == True{} : Bool}
) -> (
  ({exec.Tx.apply(net, book, root, t, high) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high) == Done{laws.Land.load(land, at, r)} : Result<&2, &2, exec.Stop, exec.Land>}) &
  ({exec.Tx.apply(net, book, root, t, high) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>})
):
  -R = Result<&2, &2, exec.Stop, exec.Land>
  +x = exec.Tx.apply(net, book, root, t, high)
  +y = exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high)
  Eng.twice(at, r, eng, ({x == Done{land} : R} -> {y == Done{laws.Land.load(land, at, r)} : R}) & ({x == Fail{exec.Why{why}} : R} -> {y == Fail{exec.Why{why}} : R}), e1 => e2 =>
    Equal.twice(Bool, laws.Read.kept(r), True{}, ({x == Done{land} : R} -> {y == Done{laws.Land.load(land, at, r)} : R}) & ({x == Fail{exec.Why{why}} : R} -> {y == Fail{exec.Why{why}} : R}), hr)(h1 => h2 =>
      (q => Equal.move(R, z => (TRes.ends(z) -> {y == TRes.load(z, at, r) : R}), x, Done{land}, q, TComm.apply(net, book, root, t, high, at, r, e1, h1))(Unit{}),
       q => Equal.move(R, z => (TRes.ends(z) -> {y == TRes.load(z, at, r) : R}), x, Fail{exec.Why{why}}, q, TComm.apply(net, book, root, t, high, at, r, e2, h2))(Unit{}))))

# far_done for one cell, from engine_far (the cell read as the file holds it).
def far_done.at(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +t: tx.Tx, +high: word.U64, +at: Nat, +r: exec.Read, -land: exec.Land, -why: String,
  +hr: {laws.Read.kept(r) == True{} : Bool}
) -> (
  ({exec.Tx.apply(net, book, root, t, high) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high) == Done{laws.Land.load(land, at, r)} : Result<&2, &2, exec.Stop, exec.Land>}) &
  ({exec.Tx.apply(net, book, root, t, high) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, r), t, high) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>})
):
  far_done.go(net, book, root, t, high, at, r, land, why, hr, hr)

# far_done (LAWS.bend), proved: from engine_far.
def far_done.proof() -> laws.Laws.far_done():
  net => book => root => t => high => at => r => land => why => hr => far_done.at(net, book, root, t, high, at, r, land, why, hr)

# A map's cell loaded on a walk that met it, then read in everywhere, is the
# tree with it read in everywhere (the cell names not its own number).
def Load.absorb(t: state.Tree, +key: hash.Hash, +node: state.Tree, +at: Nat,
  +hs: {laws.Tree.load_all(node, at, exec.ReadMap{node}) == node : state.Tree}) -> (
  {state.Tree.wants(t, key) == Some{at} : Maybe<&2, Nat>} ->
  {laws.Tree.load_all(state.Tree.load(t, key, node), at, exec.ReadMap{node}) == laws.Tree.load_all(t, at, exec.ReadMap{node}) : state.Tree}
):
  match t:
    case state.Far{b}:
      h => Equal.move(Nat, x => {laws.Tree.load_all(node, at, exec.ReadMap{node}) == laws.Tree.load_all(state.Far{x}, at, exec.ReadMap{node}) : state.Tree}, at, b,
        Equal.sym(Nat, b, at, Maybe.some_same(Nat, b, at, h)),
        Equal.move(Bool, c => {laws.Tree.load_all(node, at, exec.ReadMap{node}) == Bool.pick(state.Tree, c, node, state.Far{at}) : state.Tree}, True{}, Nat.is_eq(at, at),
          Equal.sym(Bool, Nat.is_eq(at, at), True{}, Ld.eqself(at)), hs))
    case state.Node{age, +bit, z, o}:
      Bool.case(
        hash.Hash.bit(key, bit),
        c => (
          {word.Bool.if(Maybe<&2, Nat>, c, u => state.Tree.wants(o, key), u => state.Tree.wants(z, key)) == Some{at} : Maybe<&2, Nat>} ->
          {laws.Tree.load_all(word.Bool.if(state.Tree, c, u => state.Node{age, bit, z, state.Tree.load(o, key, node)}, u => state.Node{age, bit, state.Tree.load(z, key, node), o}), at, exec.ReadMap{node})
            == state.Node{age, bit, laws.Tree.load_all(z, at, exec.ReadMap{node}), laws.Tree.load_all(o, at, exec.ReadMap{node})} : state.Tree}
        ),
        e => h => Equal.cong(state.Tree, state.Tree, x => state.Node{age, bit, laws.Tree.load_all(z, at, exec.ReadMap{node}), x},
          laws.Tree.load_all(state.Tree.load(o, key, node), at, exec.ReadMap{node}), laws.Tree.load_all(o, at, exec.ReadMap{node}), Load.absorb(o, key, node, at, hs)(h)),
        e => h => Equal.cong(state.Tree, state.Tree, x => state.Node{age, bit, x, laws.Tree.load_all(o, at, exec.ReadMap{node})},
          laws.Tree.load_all(state.Tree.load(z, key, node), at, exec.ReadMap{node}), laws.Tree.load_all(z, at, exec.ReadMap{node}), Load.absorb(z, key, node, at, hs)(h))
      )
    case state.Leaf{age, addr, body}:
      h => Empty.absurd({laws.Tree.load_all(state.Leaf{age, addr, body}, at, exec.ReadMap{node}) == laws.Tree.load_all(state.Leaf{age, addr, body}, at, exec.ReadMap{node}) : state.Tree},
        Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{at}, h)))
    case state.Void{}:
      h => Empty.absurd({state.Void{} == state.Void{} : state.Tree},
        Bool.clash(Equal.cong(Maybe<&2, Nat>, Bool, x => Maybe.some(x), None{}, Some{at}, h)))

# tx_resume (LAWS.bend) for a Tx that waited on its account's path (Anew): it
# is applied again from its start on the state with that cell loaded on the
# walk, which read in everywhere is the state with it read in (Load.absorb);
# so far_done carries it.
def tx_resume.anew(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +t: tx.Tx, +high: word.U64, +key: hash.Hash, +at: Nat, +node: state.Tree,
  -land: exec.Land, -why: String,
  +hr: {laws.Read.kept(exec.ReadMap{node}) == True{} : Bool},
  +hs: {laws.Tree.load_all(node, at, exec.ReadMap{node}) == node : state.Tree},
  +hw: {state.Tree.wants(root, key) == Some{at} : Maybe<&2, Nat>}
) -> (
  ({exec.Tx.resume(exec.Anew{net, book, root, t, high, key}, exec.ReadMap{node}) == Done{land} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, exec.ReadMap{node}), t, high) == Done{laws.Land.load(land, at, exec.ReadMap{node})} : Result<&2, &2, exec.Stop, exec.Land>}) &
  ({exec.Tx.resume(exec.Anew{net, book, root, t, high, key}, exec.ReadMap{node}) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>} ->
    {exec.Tx.apply(net, book, laws.Tree.load_all(root, at, exec.ReadMap{node}), t, high) == Fail{exec.Why{why}} : Result<&2, &2, exec.Stop, exec.Land>})
):
  -R = Result<&2, &2, exec.Stop, exec.Land>
  +root2 = state.Tree.load(root, key, node)
  Equal.move(state.Tree, x => (({exec.Tx.apply(net, book, root2, t, high) == Done{land} : R} ->
      {exec.Tx.apply(net, book, x, t, high) == Done{laws.Land.load(land, at, exec.ReadMap{node})} : R}) &
    ({exec.Tx.apply(net, book, root2, t, high) == Fail{exec.Why{why}} : R} ->
      {exec.Tx.apply(net, book, x, t, high) == Fail{exec.Why{why}} : R})),
    laws.Tree.load_all(root2, at, exec.ReadMap{node}), laws.Tree.load_all(root, at, exec.ReadMap{node}),
    Load.absorb(root, key, node, at, hs)(hw),
    far_done.at(net, book, root2, t, high, at, exec.ReadMap{node}, land, why, hr))

# A step never holds
# ------------------

# What a step can give: an Exec, a failure, or a stop for a cell (Want, Lack,
# Stall); never a Hold or a Wants, which only the loop and the Tx make. (What
# tx_resume's step waits rest on: a Hold that the loop makes is one it made of
# a step's stop, at the step's start.)
def StopOk(-A: Data, x: Result<&2, &2, exec.Stop, A>) -> Type:
  match x:
    case Done{a}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{exec.Want{a, k}}:
      Unit
    case Fail{exec.Lack{a, t}}:
      Unit
    case Fail{exec.Stall{a, t, r, e, th}}:
      Unit
    case Fail{exec.Hold{a, w, t}}:
      Empty
    case Fail{exec.Wants{a, k}}:
      Empty

def So.bind(-A: Data, -B: Data, x: Result<&2, &2, exec.Stop, A>, -k: A -> Result<&2, &2, exec.Stop, B>,
  hx: StopOk(A, x), hk: @a: A -> StopOk(B, k(a))
) -> StopOk(B, Result.bind(&2, &2, exec.Stop, A, B, x, k)):
  match x:
    case Done{a}:
      hk(a)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k1}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, r, e, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, t}}:
      hx
    case Fail{exec.Wants{a, k1}}:
      hx

def So.pick(-A: Data, c: Bool, -x: Result<&2, &2, exec.Stop, A>, -y: Result<&2, &2, exec.Stop, A>, hx: StopOk(A, x), hy: StopOk(A, y)) ->
  StopOk(A, Bool.pick(Result<&2, &2, exec.Stop, A>, c, x, y)):
  match c:
    case True{}:
      hx
    case False{}:
      hy

def So.if(-A: Data, c: Bool, -x: Unit -> Result<&2, &2, exec.Stop, A>, -y: Unit -> Result<&2, &2, exec.Stop, A>, hx: StopOk(A, x(Unit{})), hy: StopOk(A, y(Unit{}))) ->
  StopOk(A, word.Bool.if(Result<&2, &2, exec.Stop, A>, c, x, y)):
  match c:
    case True{}:
      hx
    case False{}:
      hy

def So.of_pay(x: Result<&2, &2, exec.Stop, exec.Exec>, h: PayOk(x)) -> StopOk(exec.Exec, x):
  match x:
    case Done{a}:
      Unit{}
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, r, e, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, t}}:
      h
    case Fail{exec.Wants{a, k}}:
      h

def So.of_call(x: Result<&2, &2, exec.Stop, exec.Exec>, h: CallOk(x)) -> StopOk(exec.Exec, x):
  match x:
    case Done{a}:
      Unit{}
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, r, e, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, t}}:
      h
    case Fail{exec.Wants{a, k}}:
      h

def So.pay(+e: exec.Exec, +k: Nat) -> StopOk(exec.Exec, exec.Exec.pay(e, k)):
  So.of_pay(exec.Exec.pay(e, k), PayOk.pay(e, k))

def So.pay_many(+e: exec.Exec, +price: Nat, +many: Nat) -> StopOk(exec.Exec, exec.Exec.pay.many(e, price, many)):
  So.if(exec.Exec, Nat.is_le(many, Nat.div(exec.Exec.work(e), price)),
    u => exec.Exec.pay(e, Nat.mul(many, price)), u => Fail{exec.Why{"out of work"}},
    So.pay(e, Nat.mul(many, price)), Unit{})

def So.must(+e: exec.Exec, ok: Bool, +why: String) -> StopOk(exec.Exec, exec.Exec.must(e, ok, why)):
  So.pick(exec.Exec, ok, Done{e}, Fail{exec.Why{why}}, Unit{}, Unit{})

def So.why(+what: String, r: Result<&2, &2, exec.Stop, exec.Exec>, hr: StopOk(exec.Exec, r)) -> StopOk(exec.Exec, exec.Exec.why(what, r)):
  match r:
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, t}}:
      hr
    case Fail{exec.Wants{a, k}}:
      hr
    case Done{e}:
      Unit{}

def So.run_go(+e: exec.Exec, +x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +then: exec.Then) -> StopOk(exec.Exec, exec.Exec.run.go(e, x, then)):
  So.of_call(exec.Exec.run.go(e, x, then), Ok.run_go(e, x, then))

def So.run(+e: exec.Exec, f: nanobend.Fun, arg: nanobend.Val, +then: exec.Then) -> StopOk(exec.Exec, exec.Exec.run(e, f, arg, then)):
  So.run_go(e, nanobend.Fun.call(f, arg, exec.Exec.heat(e)), then)

def So.call_go(+e: exec.Exec, +then: exec.Then) -> StopOk(exec.Exec, exec.Exec.call.go(e, then)):
  So.run(exec.Exec.born(e, exec.CALL_CELLS()), exec.Exec.call.code(e), exec.Exec.call.arg(e), then)

# The map's walks: a walk that meets a far cell stops with Want.
def So.walk_end(+e: exec.Exec, +more: Nat, t: nanobend.Toll) -> StopOk(exec.Exec, exec.Exec.walk.end(e, more, t)):
  match t:
    case nanobend.Toll{work, seen}:
      So.pay(exec.Exec.heat.put(e, nanobend.Heat.seen.put(exec.Exec.heat(e), seen)), Nat.add(work, more))

def So.walk(+e: exec.Exec, +more: Nat, +reads: List<&2, Nat>) -> StopOk(exec.Exec, exec.Exec.walk(e, more, reads)):
  So.walk_end(e, more, nanobend.Seen.reads(reads, nanobend.Heat.seen(exec.Exec.heat(e)), 0n))

def So.near_if(+key: hash.Hash, far: Maybe<&2, Nat>, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, hgo: StopOk(exec.Exec, go(Unit{}))) ->
  StopOk(exec.Exec, exec.Exec.near.if(key, far, go)):
  match far:
    case None{}:
      hgo
    case Some{at}:
      Unit{}

def So.near(+e: exec.Exec, +addr: hash.Hash, -go: Unit -> Result<&2, &2, exec.Stop, exec.Exec>, hgo: StopOk(exec.Exec, go(Unit{}))) ->
  StopOk(exec.Exec, exec.Exec.near(e, addr, go)):
  So.near_if(state.Hash.key(addr), state.Tree.wants(exec.Exec.tree(e), state.Hash.key(addr)), go, hgo)

def So.get(+e: exec.Exec, +addr: hash.Hash) -> StopOk(exec.Exec, exec.Exec.get(e, addr)):
  +root = exec.Exec.tree(e)
  So.near(e, addr, u => exec.Exec.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)),
    So.walk(e, exec.Walk.work(state.State.get.met(root, addr), 1n), state.State.get.reads(root, addr)))

def So.put(+e: exec.Exec, +addr: hash.Hash, +entry: state.Entry) -> StopOk(exec.Exec, exec.Exec.put(e, addr, entry)):
  -X = exec.Exec
  +root = exec.Exec.tree(e)
  +more = exec.Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  +reads = state.State.set.reads(root, addr)
  So.near(e, addr,
    u => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.walk(e, more, reads),
      e => Done{exec.Exec.root(exec.Exec.born(e, state.State.set.cells(root, addr, entry)), state.State.set(root, addr, entry))}),
    So.bind(X, X, exec.Exec.walk(e, more, reads),
      e => Done{exec.Exec.root(exec.Exec.born(e, state.State.set.cells(root, addr, entry)), state.State.set(root, addr, entry))},
      So.walk(e, more, reads), e => Unit{}))

# Values in the step's io: a far part stops with Lack.
def So.vnear(v: nanobend.Val) -> StopOk(Unit, exec.Val.near(v)):
  match v:
    case nanobend.VFar{at, t}:
      Unit{}
    case nanobend.VTup{c, +a, +b}:
      So.bind(Unit, Unit, exec.Val.near(a), u => exec.Val.near(b), So.vnear(a), u => So.vnear(b))
    case nanobend.VInj{c, x, a}:
      So.vnear(a)
    case nanobend.VRow{n, bits, a}:
      So.vnear(a)
    case nanobend.VNum{n}:
      Unit{}
    case nanobend.VOne{}:
      Unit{}

def So.parts(n: Nat, v: nanobend.Val) -> StopOk(List<&2, nanobend.Val>, exec.Val.parts(n, v)):
  match n v:
    case 1n+(+n) nanobend.VTup{c, a, +v}:
      So.bind(List<&2, nanobend.Val>, List<&2, nanobend.Val>, exec.Val.parts(n, v), vs => Done{a <> vs}, So.parts(n, v), vs => Unit{})
    case 1n+n nanobend.VFar{at, t}:
      Unit{}
    case 1n+n nanobend.VNum{x}:
      Unit{}
    case 1n+n nanobend.VOne{}:
      Unit{}
    case 1n+n nanobend.VInj{c, x, a}:
      Unit{}
    case 1n+n nanobend.VRow{k, bits, a}:
      Unit{}
    case 0n v:
      Unit{}

# A call and what follows an engine's run.
def So.inst_end(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +main: word.U64) -> StopOk(exec.Exec, exec.Exec.inst.end(e, addr, coin, main)):
  -X = exec.Exec
  +stat = {state.Cont{coin, main, exec.Exec.gave(e)} : state.Entry}
  So.bind(X, X, exec.Exec.put(e, addr, stat), x => Done{exec.Exec.answer(x, exec.Hash.numbs(addr))}, So.put(e, addr, stat), x => Unit{})

def So.after(+r: Result<&2, &2, exec.Stop, exec.Exec>, +then: exec.Then, hr: StopOk(exec.Exec, r)) -> StopOk(exec.Exec, exec.Exec.after(r, then)):
  match then:
    case exec.ThenInst{+addr, +coin, +main}:
      So.bind(exec.Exec, exec.Exec, exec.Exec.why("Inst: ", r), e => exec.Exec.inst.end(e, addr, coin, main), So.why("Inst: ", r, hr), e => So.inst_end(e, addr, coin, main))
    case exec.ThenCall{}:
      So.bind(exec.Exec, exec.Exec, r, e => Done{exec.Exec.call.end(e)}, hr, e => Unit{})
    case exec.ThenFirst{}:
      So.bind(exec.Exec, exec.Exec, r, e => Done{exec.Exec.call.end(e)}, hr, e => Unit{})

def So.call_k(+x: exec.Exec, +then: exec.Then) -> StopOk(exec.Exec, exec.Exec.after(exec.Exec.call.go(x, then), then)):
  So.after(exec.Exec.call.go(x, then), then, So.call_go(x, then))

def So.call(+e: exec.Exec, +then: exec.Then) -> StopOk(exec.Exec, exec.Exec.call(e, then)):
  -X = exec.Exec
  So.bind(X, X, exec.Exec.pay(e, exec.WORK_CALL()), x => exec.Exec.after(exec.Exec.call.go(x, then), then), So.pay(e, exec.WORK_CALL()),
    x => So.call_k(x, then))

# Defn.
def So.defn_end(+e: exec.Exec, +many: Nat, kept: Result<&2, &2, String, vm.Vm>) -> StopOk(exec.Exec, exec.Exec.defn.end(e, many, kept)):
  match kept:
    case Fail{why}:
      Unit{}
    case Done{book}:
      Unit{}

def So.defn_go(+e: exec.Exec, +numbs: List<&2, word.U64>, +many: Nat) -> StopOk(exec.Exec, exec.Exec.defn.go(e, numbs, many)):
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      So.defn_end(exec.Exec{book, root, high, heat, code, wait, main, gave, sent}, many, vm.Vm.keep(book, exec.Bytes.text(exec.Data.bytes(numbs, bytes.BNil{}))))

def So.defn_k(+x: exec.Exec, +numbs: List<&2, word.U64>, +many: Nat, +each: Nat) ->
  StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many), So.pay_many(x, each, many), y => So.defn_go(y, numbs, many))

def So.defn_near(+e: exec.Exec, +code: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.defn.near(e, code)):
  -X = exec.Exec
  +numbs = exec.Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  +each = Nat.mul(8n, nanobend.REACH_BYTE())
  So.bind(X, X, exec.Exec.pay(e, nanobend.REACH_WORK()), x => Result.bind(&2, &2, exec.Stop, X, X, exec.Exec.pay.many(x, each, many), y => exec.Exec.defn.go(y, numbs, many)),
    So.pay(e, nanobend.REACH_WORK()),
    x => So.defn_k(x, numbs, many, each))

def So.defn(+e: exec.Exec, +code: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.defn(e, code)):
  So.bind(Unit, exec.Exec, exec.Val.near(code), u => exec.Exec.defn.near(e, code), So.vnear(code), u => So.defn_near(e, code))

# Hash.
def So.hash_near(+e: exec.Exec, +data: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.hash.near(e, data)):
  -X = exec.Exec
  +numbs = exec.Data.numbs(data)
  +many = List.length(&2, word.U64, numbs)
  +h = hash.Hash.of(exec.Data.bytes(numbs, bytes.BNil{}))
  So.bind(X, X, exec.Exec.pay.many(e, exec.WORK_HASH(), many), x => Done{exec.Exec.answer(x, exec.Hash.numbs(h))}, So.pay_many(e, exec.WORK_HASH(), many), x => Unit{})

def So.hash(+e: exec.Exec, +data: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.hash(e, data)):
  So.bind(Unit, exec.Exec, exec.Val.near(data), u => exec.Exec.hash.near(e, data), So.vnear(data), u => So.hash_near(e, data))

# Inst.
def So.inst_k3(+x: exec.Exec, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then) ->
  StopOk(exec.Exec, exec.Exec.after(exec.Exec.run(x, fun, argm, then), then)):
  So.after(exec.Exec.run(x, fun, argm, then), then, So.run(x, fun, argm, then))

def So.inst_kf(+x: exec.Exec, +at: Maybe<&2, state.Entry>, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then) -> StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.must(x, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then), So.must(x, exec.Exec.inst.free(at), "Inst: the address is taken"), y => So.inst_k3(y, fun, argm, then))

def So.inst_k2(+x: exec.Exec, +fits: Bool, +at: Maybe<&2, state.Entry>, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then) -> StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then)))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.must(x, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then)), So.must(x, fits, "Inst: not a main and the init of its state"), y => So.inst_kf(y, at, fun, argm, then))

def So.inst_kk(+x: exec.Exec, +known: Bool, +fits: Bool, +at: Maybe<&2, state.Entry>, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then) -> StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(x, known, "Inst: the Book has no such entry"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then))))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.must(x, known, "Inst: the Book has no such entry"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then))), So.must(x, known, "Inst: the Book has no such entry"), y => So.inst_k2(y, fits, at, fun, argm, then))

def So.inst_k1(+x: exec.Exec, +addr: hash.Hash, +known: Bool, +fits: Bool, +at: Maybe<&2, state.Entry>, +fun: nanobend.Fun, +argm: nanobend.Val, +then: exec.Then) -> StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(x, addr), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then)))))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.get(x, addr), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then)))), So.get(x, addr), y => So.inst_kk(y, known, fits, at, fun, argm, then))

def So.inst_go(+e: exec.Exec, +main: word.U64, +init: word.U64, +salt: word.U64, +argm: nanobend.Val) ->
  StopOk(exec.Exec, exec.Exec.inst.go(e, main, init, salt, argm)):
  -X = exec.Exec
  +book = exec.Exec.book(e)
  +size = word.U64.from_u32(nanobend.Book.size(book))
  +known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
  +d = nanobend.Book.def(book, word.U64.lo(init))
  +stat = vm.Def.main(book, nanobend.Book.def(book, word.U64.lo(main)))
  +fits = exec.Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(exec.Exec.self(e), salt)
  +at = state.State.get(exec.Exec.tree(e), addr)
  +fun = nanobend.Def.fun(d)
  +then = {exec.ThenInst{addr, exec.Exec.inst.coin(at), main} : exec.Then}
  So.bind(X, X, exec.Exec.pay(e, exec.WORK_INST()),
    e => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(e, addr), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, known, "Inst: the Book has no such entry"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, fits, "Inst: not a main and the init of its state"), y => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.must(y, exec.Exec.inst.free(at), "Inst: the address is taken"), y => exec.Exec.after(exec.Exec.run(y, fun, argm, then), then))))),
    So.pay(e, exec.WORK_INST()),
    e => So.inst_k1(e, addr, known, fits, at, fun, argm, then))

def So.finish(+r: Result<&2, &2, exec.Stop, exec.Exec>, +then: exec.Then, hr: StopOk(exec.Exec, r)) -> StopOk(exec.Exec, exec.Exec.finish(r, then)):
  match then:
    case exec.ThenInst{+addr, +coin, +main}:
      So.bind(exec.Exec, exec.Exec, exec.Exec.after(r, exec.ThenInst{addr, coin, main}), e => exec.Exec.call(e, exec.ThenCall{}),
        So.after(r, exec.ThenInst{addr, coin, main}, hr), e => So.call(e, exec.ThenCall{}))
    case exec.ThenCall{}:
      So.after(r, exec.ThenCall{}, hr)
    case exec.ThenFirst{}:
      So.after(r, exec.ThenFirst{}, hr)

# A stop that the parts of an action gave, given back as the action's.
def So.stop(-A: Data, -B: Data, s: exec.Stop, h: StopOk(A, Fail{s})) -> StopOk(B, Fail{s}):
  match s:
    case exec.Why{w}:
      Unit{}
    case exec.Want{a, k}:
      Unit{}
    case exec.Lack{a, t}:
      Unit{}
    case exec.Stall{a, t, r, e, th}:
      Unit{}
    case exec.Hold{a, w, t}:
      h
    case exec.Wants{a, k}:
      h

def So.inst_of(+e: exec.Exec, parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, hp: StopOk(List<&2, nanobend.Val>, parts)) ->
  StopOk(exec.Exec, exec.Exec.inst.of(e, parts)):
  match parts:
    case Fail{s}:
      So.stop(List<&2, nanobend.Val>, exec.Exec, s, hp)
    case Done{main <> init <> salt <> argm <> Nil{}}:
      So.inst_go(e, nanobend.Val.numb(main), nanobend.Val.numb(init), nanobend.Val.numb(salt), argm)
    case Done{Nil{}}:
      Unit{}
    case Done{a <> Nil{}}:
      Unit{}
    case Done{a <> b <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> d <> f <> g}:
      Unit{}

def So.inst(+e: exec.Exec, +v: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.inst(e, v)):
  So.inst_of(e, exec.Val.parts(3n, v), So.parts(3n, v))

# Send.
def So.send_put(+e: exec.Exec, +self: hash.Hash, left: Maybe<&2, state.Entry>) -> StopOk(exec.Exec, exec.Exec.send.put(e, self, left)):
  match left:
    case None{}:
      Unit{}
    case Some{+l}:
      So.put(e, self, l)

def So.send_take_k(+x: exec.Exec, +self: hash.Hash, +at: Maybe<&2, state.Entry>, +coin: word.U64) ->
  StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.get(x, self), y => exec.Exec.send.put(y, self, exec.Exec.send.from(at, coin)))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.get(x, self), y => exec.Exec.send.put(y, self, exec.Exec.send.from(at, coin)), So.get(x, self),
    y => So.send_put(y, self, exec.Exec.send.from(at, coin)))

def So.send_take_go(+e: exec.Exec, +coin: word.U64, wait: List<&2, exec.Call>) -> StopOk(exec.Exec, exec.Exec.send.take.go(e, coin, wait)):
  match wait:
    case exec.Call{+self, from, n, h, stat} <> Nil{}:
      So.send_take_k(e, self, state.State.get(exec.Exec.tree(e), self), coin)
    case exec.Call{self, from, n, +have, stat} <> exec.Call{s2, f2, n2, h2, st2} <> w:
      So.pick(exec.Exec, word.U64.is_lt(have, coin), Fail{exec.Why{"Send: not enough coin"}},
        Done{exec.Exec.wait(e, exec.Call{self, from, n, word.U64.sub(have, coin), stat} <> exec.Call{s2, f2, n2, h2, st2} <> w)}, Unit{}, Unit{})
    case Nil{}:
      Unit{}

def So.send_take(+e: exec.Exec, +coin: word.U64) -> StopOk(exec.Exec, exec.Exec.send.take(e, coin)):
  So.send_take_go(e, coin, exec.Exec.calls(e))

def So.send_in(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, +into: exec.Call) -> StopOk(exec.Exec, exec.Exec.send.in(e, addr, coin, argm, into)):
  So.bind(exec.Exec, exec.Exec, exec.Exec.take(e, addr), x => Done{exec.Exec.send.into(x, coin, argm, into)}, So.put(e, addr, state.Busy{}), x => Unit{})

def So.send_give(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val, to: Maybe<&2, state.Entry>) ->
  StopOk(exec.Exec, exec.Exec.send.give(e, addr, coin, argm, to)):
  match to:
    case None{}:
      So.bind(exec.Exec, exec.Exec, exec.Exec.put(e, addr, state.User{addr, coin}), x => Done{exec.Exec.answer(x, [])}, So.put(e, addr, state.User{addr, coin}), x => Unit{})
    case Some{state.User{+key, +have}}:
      So.bind(exec.Exec, exec.Exec, exec.Exec.put(e, addr, state.User{key, word.U64.add(have, coin)}), x => Done{exec.Exec.answer(x, [])},
        So.put(e, addr, state.User{key, word.U64.add(have, coin)}), x => Unit{})
    case Some{state.Cont{+have, +n, +stat}}:
      So.send_in(e, addr, coin, argm, exec.Call{addr, exec.Exec.self(e), n, word.U64.add(have, coin), stat})
    case Some{state.Busy{}}:
      Unit{}

def So.send_to(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.send.to(e, addr, coin, argm)):
  +to = state.State.get(exec.Exec.tree(e), addr)
  So.bind(exec.Exec, exec.Exec, exec.Exec.get(e, addr), x => exec.Exec.send.give(x, addr, coin, argm, to), So.get(e, addr), x => So.send_give(x, addr, coin, argm, to))

def So.send_go_k(+x: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val) ->
  StopOk(exec.Exec, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm))):
  So.bind(exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm), So.send_take(x, coin), y => So.send_to(y, addr, coin, argm))

def So.send_go(+e: exec.Exec, +addr: hash.Hash, +coin: word.U64, +argm: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.send.go(e, addr, coin, argm)):
  So.bind(exec.Exec, exec.Exec, exec.Exec.pay(e, exec.WORK_SEND()),
    x => Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.send.take(x, coin), y => exec.Exec.send.to(y, addr, coin, argm)),
    So.pay(e, exec.WORK_SEND()), x => So.send_go_k(x, addr, coin, argm))

def So.send_of(+e: exec.Exec, parts: Result<&2, &2, exec.Stop, List<&2, nanobend.Val>>, hp: StopOk(List<&2, nanobend.Val>, parts)) ->
  StopOk(exec.Exec, exec.Exec.send.of(e, parts)):
  match parts:
    case Fail{s}:
      So.stop(List<&2, nanobend.Val>, exec.Exec, s, hp)
    case Done{+addr <> +coin <> +argm <> Nil{}}:
      So.bind(Unit, exec.Exec, exec.Val.near(addr), u => exec.Exec.send.go(e, vm.Val.hash(addr), nanobend.Val.numb(coin), argm), So.vnear(addr),
        u => So.send_go(e, vm.Val.hash(addr), nanobend.Val.numb(coin), argm))
    case Done{Nil{}}:
      Unit{}
    case Done{a <> Nil{}}:
      Unit{}
    case Done{a <> b <> Nil{}}:
      Unit{}
    case Done{a <> b <> c <> d <> f}:
      Unit{}

def So.send(+e: exec.Exec, +v: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.send(e, v)):
  So.send_of(e, exec.Val.parts(2n, v), So.parts(2n, v))

# An action, by the signs + it is under.
def So.actn(actn: nanobend.Val, +e: exec.Exec, way: Nat) -> StopOk(exec.Exec, exec.Exec.actn(actn, e, way)):
  match actn way:
    case nanobend.VInj{c, False{}, +v} 0n:
      So.defn(e, v)
    case nanobend.VInj{c, False{}, +v} 1n:
      So.inst(e, v)
    case nanobend.VInj{c, False{}, +v} 2n:
      So.send(e, v)
    case nanobend.VInj{c, True{}, +v} 2n:
      So.hash(e, v)
    case nanobend.VInj{c, True{}, v} 0n:
      So.actn(v, e, 1n)
    case nanobend.VInj{c, True{}, v} 1n:
      So.actn(v, e, 2n)
    case nanobend.VInj{c, True{}, v} 3n+w:
      So.actn(v, e, 4n+w)
    case nanobend.VInj{c, False{}, v} 3n+w:
      Unit{}
    case nanobend.VFar{b, t} way:
      Unit{}
    case nanobend.VTup{c, a, b} way:
      Unit{}
    case nanobend.VNum{n} way:
      Unit{}
    case nanobend.VOne{} way:
      Unit{}
    case nanobend.VRow{n, bits, a} way:
      Unit{}

# A main's end.
def So.done_k(+x: exec.Exec, +w: List<&2, exec.Call>, +retr: nanobend.Val) ->
  StopOk(exec.Exec, exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, w), retr), exec.ThenCall{})):
  So.call(exec.Exec.give(exec.Exec.wait(x, w), retr), exec.ThenCall{})

def So.done_go(+e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val, wait: List<&2, exec.Call>) -> StopOk(exec.Exec, exec.Exec.done.go(e, stat, retr, wait)):
  match wait:
    case exec.Call{+self, from, +n, +coin, s} <> +c <> +w2:
      So.bind(exec.Exec, exec.Exec, exec.Exec.put(e, self, state.Cont{coin, n, stat}), x => exec.Exec.call(exec.Exec.give(exec.Exec.wait(x, c <> w2), retr), exec.ThenCall{}),
        So.put(e, self, state.Cont{coin, n, stat}), x => So.done_k(x, c <> w2, retr))
    case exec.Call{self, from, n, coin, s} <> Nil{}:
      Unit{}
    case Nil{}:
      Unit{}

def So.done(+e: exec.Exec, +stat: nanobend.Val, +retr: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.done(e, stat, retr)):
  So.done_go(e, stat, retr, exec.Exec.calls(e))

# A step: StopOk. Never a Hold or a Wants.
def So.step_exec(+e: exec.Exec, +actn: nanobend.Val, +stat: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.step.exec(e, actn, stat)):
  So.bind(exec.Exec, exec.Exec, exec.Exec.actn(actn, exec.Exec.keep(e, stat), 0n), x => exec.Exec.call(x, exec.ThenCall{}),
    So.actn(actn, exec.Exec.keep(e, stat), 0n), x => So.call(x, exec.ThenCall{}))

def So.step_go(+e: exec.Exec, io: nanobend.Val) -> StopOk(exec.Exec, exec.Exec.step.go(e, io)):
  match io:
    case nanobend.VInj{c, True{}, nanobend.VTup{c2, +actn, +stat}}:
      So.step_exec(e, actn, stat)
    case nanobend.VInj{c, False{}, nanobend.VTup{c2, +stat, +retr}}:
      So.done(e, stat, retr)
    case nanobend.VInj{c, x, nanobend.VFar{b, t}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VNum{n}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VOne{}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VInj{c2, y, a}}:
      Unit{}
    case nanobend.VInj{c, x, nanobend.VRow{n, bits, a}}:
      Unit{}
    case nanobend.VFar{b, t}:
      Unit{}
    case nanobend.VTup{c, a, b}:
      Unit{}
    case nanobend.VNum{n}:
      Unit{}
    case nanobend.VOne{}:
      Unit{}
    case nanobend.VRow{n, bits, a}:
      Unit{}

def So.step(+e: exec.Exec) -> StopOk(exec.Exec, exec.Exec.step(e)):
  So.step_go(e, exec.Exec.gave(e))

# A wait in a step's io (PVal), in the loop
# ----------------------------------------

# A value read in twice is it read in once (the cell names not its number).
def Vl.idem(g: nanobend.Val, +at: Nat, +v: nanobend.Val, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}) ->
  {exec.Val.load(exec.Val.load(g, at, v), at, v) == exec.Val.load(g, at, v) : nanobend.Val}:
  match g:
    case nanobend.VFar{+b, +t}:
      Bool.case(Nat.is_eq(at, b),
        c => {exec.Val.load(Bool.pick(nanobend.Val, c, v, nanobend.VFar{b, t}), at, v) == Bool.pick(nanobend.Val, c, v, nanobend.VFar{b, t}) : nanobend.Val},
        e => hv,
        e => Equal.move(Bool, d => {Bool.pick(nanobend.Val, d, v, nanobend.VFar{b, t}) == nanobend.VFar{b, t} : nanobend.Val}, False{}, Nat.is_eq(at, b), e, {==}))
    case nanobend.VTup{+k, +a, +b}:
      Equal.move(nanobend.Val, z => {nanobend.VTup{k, exec.Val.load(exec.Val.load(a, at, v), at, v), exec.Val.load(exec.Val.load(b, at, v), at, v)} == nanobend.VTup{k, z, exec.Val.load(b, at, v)} : nanobend.Val},
        exec.Val.load(exec.Val.load(a, at, v), at, v), exec.Val.load(a, at, v), Vl.idem(a, at, v, hv),
        Equal.cong(nanobend.Val, nanobend.Val, z => nanobend.VTup{k, exec.Val.load(exec.Val.load(a, at, v), at, v), z},
          exec.Val.load(exec.Val.load(b, at, v), at, v), exec.Val.load(b, at, v), Vl.idem(b, at, v, hv)))
    case nanobend.VInj{+k, +x, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, z => nanobend.VInj{k, x, z}, exec.Val.load(exec.Val.load(a, at, v), at, v), exec.Val.load(a, at, v), Vl.idem(a, at, v, hv))
    case nanobend.VRow{+n, +bits, +a}:
      Equal.cong(nanobend.Val, nanobend.Val, z => nanobend.VRow{n, bits, z}, exec.Val.load(exec.Val.load(a, at, v), at, v), exec.Val.load(a, at, v), Vl.idem(a, at, v, hv))
    case nanobend.VOne{}:
      {==}
    case nanobend.VNum{x}:
      {==}

# The io read in where a step waited for it, then everything read in, is
# everything read in.
def Vl.give(+g: nanobend.Val, +at: Nat, +v: nanobend.Val, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}) ->
  {laws.Read.load(exec.Val.load(g, at, v), at, exec.ReadVal{v}) == laws.Read.load(g, at, exec.ReadVal{v}) : nanobend.Val}:
  Equal.trans(nanobend.Val, laws.Read.load(exec.Val.load(g, at, v), at, exec.ReadVal{v}), exec.Val.load(exec.Val.load(g, at, v), at, v), laws.Read.load(g, at, exec.ReadVal{v}),
    Equal.sym(nanobend.Val, exec.Val.load(exec.Val.load(g, at, v), at, v), laws.Read.load(exec.Val.load(g, at, v), at, exec.ReadVal{v}), Read.load_val(exec.Val.load(g, at, v), at, v)),
    Equal.trans(nanobend.Val, exec.Val.load(exec.Val.load(g, at, v), at, v), exec.Val.load(g, at, v), laws.Read.load(g, at, exec.ReadVal{v}),
      Vl.idem(g, at, v, hv), Read.load_val(g, at, v)))

def Load.give_val(e: exec.Exec, +at: Nat, +v: nanobend.Val, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}) ->
  {Exec.load(exec.Exec.give(e, exec.Val.load(exec.Exec.gave(e), at, v)), at, exec.ReadVal{v}) == Exec.load(e, at, exec.ReadVal{v}) : exec.Exec}:
  match e:
    case exec.Exec{book, root, high, heat, code, wait, main, +gave, sent}:
      Equal.cong(nanobend.Val, exec.Exec, z => exec.Exec{book, laws.Tree.load_all(root, at, exec.ReadVal{v}), high, heat, code, Calls.load(wait, at, exec.ReadVal{v}), main, z, sent},
        laws.Read.load(exec.Val.load(gave, at, v), at, exec.ReadVal{v}), laws.Read.load(gave, at, exec.ReadVal{v}), Vl.give(gave, at, v, hv))

# What a body's loop that held for the value `at` in a step's io gives, once
# resumed with v (Tx.resume.run's PVal): what the loop gives on the state with
# v read in, if it ends. Of any other hold or end: nothing here.
def PWait(x: Result<&2, &2, exec.Stop, exec.Exec>, -y: Result<&2, &2, exec.Stop, exec.Exec>, +at: Nat, +v: nanobend.Val) -> Type:
  match x:
    case Fail{exec.Hold{a, exec.PVal{a2, t, e}, tu}}:
      {a2 == at : Nat} -> Comm(exec.Tx.resume.run(exec.PVal{a2, t, e}, exec.ReadVal{v}, tu), y, at, exec.ReadVal{v})
    case Fail{exec.Hold{a, exec.PMap{k, e}, tu}}:
      Unit
    case Fail{exec.Hold{a, exec.PRun{t, ran, e, th}, tu}}:
      Unit
    case Fail{exec.Why{w}}:
      Unit
    case Fail{exec.Want{a, k}}:
      Unit
    case Fail{exec.Lack{a, t}}:
      Unit
    case Fail{exec.Stall{a, t, ran, e, th}}:
      Unit
    case Fail{exec.Wants{a, k}}:
      Unit
    case Done{e}:
      Unit

# The step that held: its loop from its start, the value read in its io.
def PWait.lack(+e: exec.Exec, +t: Nat, +a: Nat, +tt: U32, +at: Nat, +v: nanobend.Val,
  eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}
) -> PWait(Fail{exec.Hold{a, exec.PVal{a, tt, e}, 1n+t}}, exec.Exec.loop(1n+t, Exec.load(e, at, exec.ReadVal{v})), at, v):
  h => Equal.move(Nat, b => Comm(exec.Tx.resume.run(exec.PVal{b, tt, e}, exec.ReadVal{v}, 1n+t), exec.Exec.loop(1n+t, Exec.load(e, at, exec.ReadVal{v})), at, exec.ReadVal{v}), at, a,
    Equal.sym(Nat, a, at, h),
    Equal.move(exec.Exec, z => Comm(exec.Exec.loop(1n+t, exec.Exec.give(e, exec.Val.load(exec.Exec.gave(e), at, v))), exec.Exec.loop(1n+t, z), at, exec.ReadVal{v}),
      Exec.load(exec.Exec.give(e, exec.Val.load(exec.Exec.gave(e), at, v)), at, exec.ReadVal{v}), Exec.load(e, at, exec.ReadVal{v}),
      Load.give_val(e, at, v, hv),
      Comm.loop(1n+t, exec.Exec.give(e, exec.Val.load(exec.Exec.gave(e), at, v)), at, exec.ReadVal{v}, eng, hc)))

def PW.loop_done(e1: exec.Exec, +t: Nat, +at: Nat, +v: nanobend.Val,
  hrest: @x: exec.Exec -> PWait(exec.Exec.loop(t, x), exec.Exec.loop(t, Exec.load(x, at, exec.ReadVal{v})), at, v)
) -> PWait(exec.Exec.loop.next(Done{e1}, x => exec.Exec.loop(t, x), t), exec.Exec.loop.next(Done{Exec.load(e1, at, exec.ReadVal{v})}, x => exec.Exec.loop(t, x), t), at, v):
  match e1:
    case exec.Exec{book, root, high, heat, code, wait, main, gave, sent}:
      match wait:
        case Nil{}:
          Unit{}
        case exec.Call{s, f, n, c, st} <> w:
          hrest(exec.Exec{book, root, high, heat, code, exec.Call{s, f, n, c, st} <> w, main, gave, sent})

def PW.loop_go(x: Result<&2, &2, exec.Stop, exec.Exec>, +e: exec.Exec, +t: Nat, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val},
  hx: Comm(x, exec.Exec.step(Exec.load(e, at, exec.ReadVal{v})), at, exec.ReadVal{v}), hs: StopOk(exec.Exec, x),
  hrest: @y: exec.Exec -> PWait(exec.Exec.loop(t, y), exec.Exec.loop(t, Exec.load(y, at, exec.ReadVal{v})), at, v)
) -> PWait(exec.Exec.loop.go(x, z => exec.Exec.loop(t, z), e, t), exec.Exec.loop.go(exec.Exec.step(Exec.load(e, at, exec.ReadVal{v})), z => exec.Exec.loop(t, z), Exec.load(e, at, exec.ReadVal{v}), t), at, v):
  match x:
    case Done{e1}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, exec.Exec.step(Exec.load(e, at, exec.ReadVal{v})), Done{Exec.load(e1, at, exec.ReadVal{v})}, hx(Unit{})) :
        PWait(exec.Exec.loop.go(Done{e1}, z => exec.Exec.loop(t, z), e, t), exec.Exec.loop.go(_, z => exec.Exec.loop(t, z), Exec.load(e, at, exec.ReadVal{v}), t), at, v)
      PW.loop_done(e1, t, at, v, hrest)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{+a, +tt}}:
      PWait.lack(e, t, a, tt, at, v, eng, hc, hv)
    case Fail{exec.Stall{a, tt, ran, e1, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(PWait(exec.Exec.loop.go(Fail{exec.Hold{a, w, tu}}, z => exec.Exec.loop(t, z), e, t), exec.Exec.loop.go(exec.Exec.step(Exec.load(e, at, exec.ReadVal{v})), z => exec.Exec.loop(t, z), Exec.load(e, at, exec.ReadVal{v}), t), at, v), hs)
    case Fail{exec.Wants{a, k}}:
      Empty.absurd(PWait(exec.Exec.loop.go(Fail{exec.Wants{a, k}}, z => exec.Exec.loop(t, z), e, t), exec.Exec.loop.go(exec.Exec.step(Exec.load(e, at, exec.ReadVal{v})), z => exec.Exec.loop(t, z), Exec.load(e, at, exec.ReadVal{v}), t), at, v), hs)

# A body's loop that held for a value in a step's io, resumed with it, ends as
# the loop on the state with it read in (if it ends).
def PW.loop(turns: Nat, +e: exec.Exec, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}
) -> PWait(exec.Exec.loop(turns, e), exec.Exec.loop(turns, Exec.load(e, at, exec.ReadVal{v})), at, v):
  match turns:
    case 0n:
      Unit{}
    case 1n+(+t):
      PW.loop_go(exec.Exec.step(e), e, t, at, v, eng, hc, hv, Comm.step(e, at, exec.ReadVal{v}, eng, hc), So.step(e), y => PW.loop(t, y, at, v, eng, hc, hv))

def PW.first(x: Result<&2, &2, exec.Stop, exec.Exec>, +x0: exec.Exec, +turns: Nat, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val},
  hx: Comm(x, exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), at, exec.ReadVal{v}), hk: CallOk(x)
) -> PWait(exec.Exec.first(x, y => exec.Exec.loop(turns, y), turns), exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v):
  match x:
    case Done{e1}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), Done{Exec.load(e1, at, exec.ReadVal{v})}, hx(Unit{})) :
        PWait(exec.Exec.loop(turns, e1), exec.Exec.first(_, y => exec.Exec.loop(turns, y), turns), at, v)
      PW.loop(turns, e1, at, v, eng, hc, hv)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Empty.absurd(PWait(exec.Exec.first(Fail{exec.Want{a, k}}, y => exec.Exec.loop(turns, y), turns), exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v), hk)
    case Fail{exec.Lack{a, t}}:
      Empty.absurd(PWait(exec.Exec.first(Fail{exec.Lack{a, t}}, y => exec.Exec.loop(turns, y), turns), exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v), hk)
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(PWait(exec.Exec.first(Fail{exec.Hold{a, w, tu}}, y => exec.Exec.loop(turns, y), turns), exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v), hk)
    case Fail{exec.Wants{a, k}}:
      Empty.absurd(PWait(exec.Exec.first(Fail{exec.Wants{a, k}}, y => exec.Exec.loop(turns, y), turns), exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v), hk)

def PW.run_k(+x0: exec.Exec, +turns: Nat, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}
) -> PWait(exec.Exec.first(exec.Exec.call(x0, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns),
  exec.Exec.first(exec.Exec.call(Exec.load(x0, at, exec.ReadVal{v}), exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), at, v):
  PW.first(exec.Exec.call(x0, exec.ThenFirst{}), x0, turns, at, v, eng, hc, hv, Comm.call(x0, exec.ThenFirst{}, at, exec.ReadVal{v}, eng), Ok.call_first(x0))

def PW.bind_pay(p: Result<&2, &2, exec.Stop, exec.Exec>, +e: exec.Exec, +owed: Nat, +turns: Nat, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val},
  hp: Comm(p, exec.Exec.pay(Exec.load(e, at, exec.ReadVal{v}), owed), at, exec.ReadVal{v}), ho: PayOk(p)
) -> PWait(Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, p, x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns)), Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay(Exec.load(e, at, exec.ReadVal{v}), owed), x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns)), at, v):
  match p:
    case Done{x}:
      %Equal.sym(Result<&2, &2, exec.Stop, exec.Exec>, exec.Exec.pay(Exec.load(e, at, exec.ReadVal{v}), owed), Done{Exec.load(x, at, exec.ReadVal{v})}, hp(Unit{})) :
        PWait(exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns), Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, _, x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns)), at, v)
      PW.run_k(x, turns, at, v, eng, hc, hv)
    case Fail{exec.Why{w}}:
      Unit{}
    case Fail{exec.Want{a, k}}:
      Unit{}
    case Fail{exec.Lack{a, t}}:
      Unit{}
    case Fail{exec.Stall{a, t, ran, e1, th}}:
      Unit{}
    case Fail{exec.Hold{a, w, tu}}:
      Empty.absurd(PWait(Fail{exec.Hold{a, w, tu}}, Result.bind(&2, &2, exec.Stop, exec.Exec, exec.Exec, exec.Exec.pay(Exec.load(e, at, exec.ReadVal{v}), owed), x => exec.Exec.first(exec.Exec.call(x, exec.ThenFirst{}), y => exec.Exec.loop(turns, y), turns)), at, v), ho)
    case Fail{exec.Wants{a, k}}:
      Unit{}

# A body's run (its fee's walks paid, the first call, the loop) that held for
# a value in a step's io, resumed with it: as the run on the state with it
# read in, if it ends.
def PW.tx_run(+e: exec.Exec, +owed: Nat, +turns: Nat, +at: Nat, +v: nanobend.Val,
  +eng: {laws.Read.kept(exec.ReadVal{v}) == True{} : Bool}, +hc: {laws.Val.top_kept(v) == True{} : Bool}, +hv: {exec.Val.load(v, at, v) == v : nanobend.Val}
) -> PWait(exec.Tx.apply.run(e, owed, turns), exec.Tx.apply.run(Exec.load(e, at, exec.ReadVal{v}), owed, turns), at, v):
  PW.bind_pay(exec.Exec.pay(e, owed), e, owed, turns, at, v, eng, hc, hv, Comm.pay(e, owed, at, exec.ReadVal{v}), PayOk.pay(e, owed))
