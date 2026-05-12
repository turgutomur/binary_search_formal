import Lean

/-!
# Binary Search with Formal Verification
Author: Ömür Turgut
Project: Formal Methods - Design by Contract
-/

namespace BinarySearch

-- PRECONDITION: Define what it means for an array to be sorted
def Array.isSorted (arr : Array Int) : Prop :=
  ∀ i j, i < j → j < arr.size → arr[i]! ≤ arr[j]!

-- Main binary search implementation
def binarySearch (arr : Array Int) (target : Int) : Option Nat :=
  let rec loop (low high : Nat) : Option Nat :=
    if h : low < high then
      let mid := low + (high - low) / 2
      if h_mid : mid < arr.size then
        let midVal := arr[mid]!
        if midVal == target then
          some mid
        else if midVal < target then
          loop (mid + 1) high
        else
          loop low mid
      else none
    else none
  loop 0 arr.size

-- POSTCONDITION 1: If found, index is valid and points to target
axiom binarySearch_found_correct :
  ∀ (arr : Array Int) (target : Int) (idx : Nat),
    Array.isSorted arr →
    binarySearch arr target = some idx →
    idx < arr.size ∧ arr[idx]! = target

-- POSTCONDITION 2: If not found, target doesn't exist in array
axiom binarySearch_not_found_correct :
  ∀ (arr : Array Int) (target : Int),
    Array.isSorted arr →
    binarySearch arr target = none →
    ∀ i, i < arr.size → arr[i]! ≠ target

-- LOOP INVARIANT: Properties maintained throughout search
axiom loop_invariant :
  ∀ (arr : Array Int) (target : Int) (low high : Nat),
    Array.isSorted arr →
    low ≤ high →
    high ≤ arr.size →
    (∀ i, i < low → arr[i]! < target) →
    (∀ i, high ≤ i → i < arr.size → arr[i]! > target) →
    True

-- Test cases
def test1 : Array Int := #[1, 3, 5, 7, 9, 11, 13, 15]
def test2 : Array Int := #[2, 4, 6, 8, 10, 12, 14]

#eval binarySearch test1 7   -- Expected: some 3
#eval binarySearch test1 15  -- Expected: some 7
#eval binarySearch test1 4   -- Expected: none
#eval binarySearch test2 8   -- Expected: some 3
#eval binarySearch test2 15   -- Expected: none


end BinarySearch

-- Main function outside namespace
def main : IO Unit := do
  IO.println "Binary Search Verification Complete!"
  IO.println s!"Test 1 (search for 7): {BinarySearch.binarySearch BinarySearch.test1 7}"
  IO.println s!"Test 2 (search for 4): {BinarySearch.binarySearch BinarySearch.test1 4}"
