import Base
import ../../bend/word.bend as word

# Review model: paid is charged on this activation's successful path.
# offset and width describe one actual byte access above the active base.
type Step is Data:
  Call{paid: Nat, retained: Nat}
  Access{offset: U32, width: U32}
  Tail{before: Nat, after: Nat}

# One local interval, including an access's last byte.
def local_bytes() -> U32:
  134217728

def Step.fits(s: Step) -> Bool:
  match s:
    case Call{paid, retained}:
      Nat.is_le(retained, Nat.mul(3n, paid))
    case Access{+offset, width}:
      U32.is_le(offset, local_bytes()) &&
        U32.is_le(width, (local_bytes() - offset : U32))
    case Tail{before, after}:
      Nat.is_eq(before, after)

# This is a proof obligation for a concrete lowering, not an axiom
# or a claim about arbitrary lower/reachable functions.
def LoweringFits(Trace: Type, lower: (Trace -> Step),
                 reachable: (Trace -> Type), prefix: Trace) -> Type:
  (reachable(prefix) -> {Step.fits(lower(prefix)) == True{} : Bool})

# The exact finite constants below fit in U64, without wraparound.
def upper_bytes() -> word.U64:
  chain = word.U64.mul(word.U64{24, 0}, word.U64{268435456, 0})
  word.U64.add(chain, word.U64.from_u32((16 + local_bytes() : U32)))

law budget_has_headroom:
  {word.U64.is_lt(upper_bytes(), word.U64{0, 2}) == True{} : Bool}

def budget_has_headroom():
  {==}

law budget_extent:
  {upper_bytes() == word.U64{2281701392, 1} : word.U64}

def budget_extent():
  {==}
