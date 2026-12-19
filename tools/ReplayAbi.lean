import Lean.Data.Json
import Percolator.InsuranceModule
import Percolator.PercolatorVault

open Lean LeanSVM

local instance : FromJson UInt8 where
  fromJson? value := do
    let n ← value.getNat?
    if n ≥ 256 then throw s!"invalid byte {n}"
    return n.toUInt8

private inductive Observation where
  | bytesOf (label : String) (offset : Nat) (expected : Array UInt8)
  | lamOf (label : String) (offset : Nat) (expected : UInt64)
  deriving FromJson

private structure Replay where
  name : String
  program : String
  slot : UInt64
  image : Array UInt8
  code : UInt64
  checks : Array Observation
  deriving FromJson

/-- Execute the reference entrypoint before account reaping, as in the AnTT ABI fixtures. -/
private def runReplay (c : Replay) : IO Unit := do
  let entry ← match c.program with
    | "100" => pure Percolator.InsuranceModule.entrypoint
    | "101" => pure Percolator.PercolatorVault.entrypoint
    | id => throw <| IO.userError s!"{c.name}: unknown fixture program {id}"
  let initial : SvmState := {
    slot := c.slot
    mem := fun addr =>
      if addr < ACC_MEM_LO then 0 else c.image[(addr - ACC_MEM_LO).toNat]?.getD 0
    cpiHandler := fun mem _ => (1, mem)
  }
  let (code, finalState) := entry ACC_MEM_LO initial
  unless code == c.code do
    throw <| IO.userError s!"{c.name}: expected return code {c.code}, got {code}"
  for check in c.checks do
    match check with
    | .lamOf label offset expected =>
      let actual := finalState.readU64 (ACC_MEM_LO + offset.toUInt64 + ABI.accLamportsOffset)
      unless actual == expected do
        throw <| IO.userError s!"{label}: expected {expected} lamports, got {actual}"
    | .bytesOf label offset expected =>
      let account := ACC_MEM_LO + offset.toUInt64
      let len := finalState.readU64 (account + ABI.accDataLenOffset)
      unless len.toNat == expected.size do
        throw <| IO.userError s!"{label}: expected {expected.size} data bytes, got {len}"
      let data := AccountView.dataPtr account
      for i in [:expected.size] do
        let actual := finalState.mem (data + i.toUInt64)
        unless actual == expected[i]! do
          throw <| IO.userError s!"{label}: byte {i}: expected {expected[i]!}, got {actual}"
  IO.println s!"ok {c.name}"

def main (args : List String) : IO Unit := do
  let [file] := args | throw <| IO.userError "usage: lean --run ReplayAbi.lean CASES.json"
  let json ← IO.ofExcept <| Json.parse (← IO.FS.readFile file)
  let cases ← IO.ofExcept <| fromJson? (α := Array Replay) json
  if cases.isEmpty then throw <| IO.userError "no ABI cases to replay"
  for c in cases do runReplay c
