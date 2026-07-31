-- S and A, B are implicit in Lean 4. 
-- We use Lean's built-in `StateM` which is identical to your pure Python State class.

/-- --- 2. Simulation Immutable Structures --- -/
structure SimState where
  position : Float
  energy : Float
  deriving Inhabited, Repr

structure SimHistory where
  positions : Array Float
  energies : Array Float
  deriving Inhabited, Repr

-- Lean's built-in Pseudo-Random Number Generator type
abbrev RngState := StdGen

/-- Helper function to generate a uniform Float in [lo, hi] purely -/
def uniform (lo hi : Float) : StateM RngState Float := do
  let gen ← get
  let (n, gen') := RandomGen.next gen
  set gen'
  let (minVal, maxVal) := RandomGen.range gen
  let range := (maxVal - minVal).toFloat
  let val := (n - minVal).toFloat / range
  return lo + val * (hi - lo)


/-- --- 3. Optimized Simulation Loop (The Engine) --- -/
def runSimulation (numTrials : Nat) (beta : Float) (initialState : SimState) : StateM RngState SimHistory := do
  
  -- A tail-recursive loop replaces the Python 'for' loop. 
  -- Lean's Tail-Call Optimization (TCO) prevents memory explosion.
  let rec loop (trialsLeft : Nat) (currentPos currentEng : Float)
               (positions energies : Array Float) : StateM RngState SimHistory := do
    if trialsLeft == 0 then
      return ⟨positions, energies⟩
    else
      -- 1. Propose state
      let u1 ← uniform (-1.0) 1.0
      let delta := 0.5 * u1
      let posNew := currentPos + delta
      let engNew := (posNew * posNew) / beta 
      let deltaEng := engNew - currentEng

      -- 2. Acceptance check
      let u2 ← uniform 0.0 1.0
      let (nextPos, nextEng) := 
        if u2 < Float.exp (-beta * deltaEng) then
          (posNew, engNew)
        else
          (currentPos, currentEng)

      -- 3. In-place push (Lean mutates under the hood when uniquely owned)
      loop (trialsLeft - 1) nextPos nextEng (positions.push nextPos) (energies.push nextEng)

  -- Initialize loop
  let initPos := initialState.position
  let initEng := initialState.energy
  loop (numTrials - 1) initPos initEng #[initPos] #[initEng]


/-- --- 4. Execution --- -/
def main : IO Unit := do
  -- Set up our initial pure seed environment
  let initialRng := mkStdGen 43279857

  -- Generate beta purely from our generator
  -- StateM.run executes the monad, returning (Value, NewState)
  let (betaVal, rngAfterBeta) := (uniform 1.0 2.0).run initialRng
  IO.println s!"Expected energy: {0.5 / betaVal}"

  -- Run simulation via the Monad
  let numTrials := 1000000
  let simMonad := runSimulation numTrials betaVal ⟨0.0, 0.0⟩

  -- Unwrapping the Monad
  let (history, _) := simMonad.run rngAfterBeta

  -- Summary Analysis
  IO.println s!"Actual Positions recorded: {history.positions.size}"
  
  -- Note: Python's numpy truncates large arrays automatically when printing.
  -- Lean prints the whole array, so we explicitly print the last element here.
  if history.positions.size > 0 then
    IO.println s!"Final Position: {history.positions.getLast!}"
    IO.println s!"Final Energy: {history.energies.getLast!}"
