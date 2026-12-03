/-!
Tests targeted task wakeups across dedicated threads, pool workers (`IO.asTask`),
multiple waiters on the same task/promise, `(sync := true)` continuations alongside
blocked waiters, and `IO.waitAny` running concurrently with unrelated task completions.
-/

private def check (name : String) (cond : Bool) : IO Unit := do
  if !cond then
    throw <| IO.userError s!"{name}: failed"

/-- Many dedicated threads each waiting on their own distinct promise. -/
private def testDistinctWaiters : IO Unit := do
  let n := 24
  let mut promises : Array (IO.Promise Nat) := #[]
  let mut workers : Array (Task (Except IO.Error Nat)) := #[]
  for i in [:n] do
    let p ← IO.Promise.new
    promises := promises.push p
    let w ← IO.asTask (prio := .dedicated) do
      let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
      return v + i
    workers := workers.push w
  -- Resolve in shuffled order
  for step in [:n] do
    let idx := (step * 7 + 3) % n
    if h : idx < promises.size then
      promises[idx].resolve (idx * 10)
  for i in [:n] do
    if h : i < workers.size then
      let v ← IO.ofExcept (← IO.wait workers[i])
      check s!"distinct waiter {i}" (v == i * 11)

/-- Many threads waiting concurrently on the exact same promise (multi-node waiter list). -/
private def testSharedWaiters : IO Unit := do
  let n := 16
  let p ← IO.Promise.new
  let ready ← IO.mkRef 0
  let mut workers : Array (Task (Except IO.Error Nat)) := #[]
  for i in [:n] do
    let w ← IO.asTask (prio := .dedicated) do
      ready.modify (· + 1)
      let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
      return v + i
    workers := workers.push w
  while (← ready.get) < n do
    IO.sleep 1
  IO.sleep 10
  p.resolve 42
  for i in [:n] do
    if h : i < workers.size then
      let v ← IO.ofExcept (← IO.wait workers[i])
      check s!"shared waiter {i}" (v == 42 + i)

/-- Pool workers calling `IO.wait` / `Task.get` (exercises `in_pool` worker scaling). -/
private def testPoolWorkers : IO Unit := do
  let n := 16
  let p ← IO.Promise.new
  let mut workers : Array (Task (Except IO.Error Nat)) := #[]
  for i in [:n] do
    let w ← IO.asTask do
      let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
      return v + i
    workers := workers.push w
  IO.sleep 10
  p.resolve 100
  for i in [:n] do
    if h : i < workers.size then
      let v ← IO.ofExcept (← IO.wait workers[i])
      check s!"pool waiter {i}" (v == 100 + i)

/-- Task with both a `(sync := true)` dependent continuation and active `IO.wait` waiters. -/
private def testSyncDepWithWaiters : IO Unit := do
  let p ← IO.Promise.new
  let contRan ← IO.Promise.new
  let _dep ← BaseIO.mapTask (sync := true) (t := p.result?) fun
    | some v => contRan.resolve (v * 2)
    | none => pure ()
  let w1 ← IO.asTask (prio := .dedicated) do
    let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
    return v
  let w2 ← IO.asTask (prio := .dedicated) do
    let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
    return v + 1
  IO.sleep 10
  p.resolve 7
  let v1 ← IO.ofExcept (← IO.wait w1)
  let v2 ← IO.ofExcept (← IO.wait w2)
  let some c ← IO.wait contRan.result? | throw <| IO.userError "cont dropped"
  check "sync dep waiter 1" (v1 == 7)
  check "sync dep waiter 2" (v2 == 8)
  check "sync dep cont" (c == 14)

/-- `IO.waitAny` works alongside unrelated task completions. -/
private def testWaitAny : IO Unit := do
  let p1 ← IO.Promise.new
  let p2 ← IO.Promise.new
  let waiter ← IO.asTask (prio := .dedicated) do
    IO.waitAny [p1.result?, p2.result?]
  -- Resolve unrelated promises while `waitAny` is sleeping
  for i in [:50] do
    let u ← IO.Promise.new
    u.resolve i
  IO.sleep 10
  p2.resolve 99
  let some v ← IO.ofExcept (← IO.wait waiter) | throw <| IO.userError "waitAny dropped"
  check "waitAny result" (v == 99)
  p1.resolve 1

/-- Rapid repeated waits on the same thread reuse the thread-local condvar cleanly. -/
private def testRapidReuse : IO Unit := do
  let mut acc := 0
  for i in [:500] do
    let p ← IO.Promise.new
    let _ ← IO.asTask do
      p.resolve i
    let some v ← IO.wait p.result? | throw <| IO.userError "dropped"
    acc := acc + v
  check "rapid reuse sum" (acc == 500 * 499 / 2)

def main : IO Unit := do
  testDistinctWaiters
  testSharedWaiters
  testPoolWorkers
  testSyncDepWithWaiters
  testWaitAny
  testRapidReuse
  IO.println "ok"
