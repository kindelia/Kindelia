import Base
import ./StackLaws.bend as stack

# Positive controls mirror the two sibling-call displacements from the JIT run.
law sibling_calls:
  {stack.Step.fits(stack.Call{3n, 2n}) && stack.Step.fits(stack.Call{5n, 3n}) == True{} : Bool}

law work_cannot_be_borrowed:
  {stack.Step.fits(stack.Call{0n, 1n}) == False{} : Bool}

law aligned_access_inside:
  {stack.Step.fits(stack.Access{134217720, 8}) == True{} : Bool}

law crossing_last_byte:
  {stack.Step.fits(stack.Access{134217724, 8}) == False{} : Bool}

law tail_preserves_base:
  {stack.Step.fits(stack.Tail{16n, 16n}) == True{} : Bool}

law different_tail_base:
  {stack.Step.fits(stack.Tail{16n, 24n}) == False{} : Bool}

def sibling_calls():
  {==}

def work_cannot_be_borrowed():
  {==}

def aligned_access_inside():
  {==}

def crossing_last_byte():
  {==}

def tail_preserves_base():
  {==}

def different_tail_base():
  {==}
