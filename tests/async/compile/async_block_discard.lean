import Std.Async

/-!
Tests that `Async.block`, `EAsync.block`, `ETask.block`, `AsyncTask.block`, and `BaseAsync.wait`
still block for task completion even when their return values are discarded or all match branches
produce the same result (regression test against dead-code elimination of pure `Task.get`).
-/

open Std.Async

private def check (failures : IO.Ref (Array String)) (name : String) (cond : Bool) : IO Unit := do
  if !cond then
    failures.modify (·.push name)

private def testAsyncBlockSleepDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let t0 ← IO.monoMsNow
  discard <| (Std.Async.sleep 80 : Async Unit).block.toBaseIO
  let dt := (← IO.monoMsNow) - t0
  check failures s!"Async.block sleep discard (elapsed {dt}ms)" (dt >= 40)

private def testAsyncBlockDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  discard <| (do
    Std.Async.sleep 50
    done.set true : Async Unit).block.toBaseIO
  check failures "Async.block discard" (← done.get)

private def testAsyncBlockMatchSameArm (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  match ← (do
    Std.Async.sleep 50
    done.set true : Async Unit).block.toBaseIO with
  | .ok _ => pure ()
  | .error _ => pure ()
  check failures "Async.block match same arm" (← done.get)

private def testEAsyncBlockDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  let comp : EAsync String Unit :=
    BaseAsync.await (← EIO.asTask do
      IO.sleep 50
      done.set true)
  discard <| comp.block.toBaseIO
  check failures "EAsync.block discard" (← done.get)

private def testETaskBlockDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  let task : ETask String Unit ← EIO.asTask do
    IO.sleep 50
    done.set true
  discard <| task.block.toBaseIO
  check failures "ETask.block discard" (← done.get)

private def testAsyncTaskBlockDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  let task : AsyncTask Unit ← IO.asTask do
    IO.sleep 50
    done.set true
  discard <| task.block.toBaseIO
  check failures "AsyncTask.block discard" (← done.get)

private def testBaseAsyncWaitDiscard (failures : IO.Ref (Array String)) : IO Unit := do
  let done ← IO.mkRef false
  let comp : BaseAsync Unit :=
    BaseAsync.await (← BaseIO.asTask do
      IO.sleep 50
      done.set true)
  let _ ← comp.wait
  check failures "BaseAsync.wait discard" (← done.get)

private def testErrorPropagation (failures : IO.Ref (Array String)) : IO Unit := do
  let r1 ← (throw (IO.userError "boom") : Async Unit).block.toBaseIO
  check failures "Async.block error propagation" (!r1.isOk)
  let r2 ← (EAsync.throw "boom" : EAsync String Unit).block.toBaseIO
  check failures "EAsync.block error propagation" (r2 matches .error "boom")
  let t1 : ETask String Unit ← EIO.asTask (throw "boom")
  let r3 ← t1.block.toBaseIO
  check failures "ETask.block error propagation" (r3 matches .error "boom")
  let t2 : AsyncTask Unit ← IO.asTask (throw <| IO.userError "boom")
  let r4 ← t2.block.toBaseIO
  check failures "AsyncTask.block error propagation" (!r4.isOk)

def main : IO Unit := do
  let failures ← IO.mkRef #[]
  testAsyncBlockSleepDiscard failures
  testAsyncBlockDiscard failures
  testAsyncBlockMatchSameArm failures
  testEAsyncBlockDiscard failures
  testETaskBlockDiscard failures
  testAsyncTaskBlockDiscard failures
  testBaseAsyncWaitDiscard failures
  testErrorPropagation failures
  let fs ← failures.get
  if !fs.isEmpty then
    throw <| IO.userError s!"failed: {", ".intercalate fs.toList}"
  IO.println "ok"
