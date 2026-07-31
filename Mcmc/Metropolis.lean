-- Metropolis.lean
import Utils
import Stats

def initPositionHarmonic : Float := 0.0

def harmonicEnergy (position beta : Float) : Float :=
  (position * position) / beta

def acceptProb (oldEnergy newEnergy beta : Float) : Float :=
  let p := Float.exp (-beta * (newEnergy - oldEnergy))
  if p < 1.0 then p else 1.0

def mcAttemptTrans (oldPosition maxDisp : Float) : StateM RngState Float := do
  let disp ← uniform (-maxDisp) maxDisp
  return oldPosition + disp

def mcAccept (oldEnergy newEnergy beta : Float) : StateM RngState Bool := do
  let acceptance := acceptProb oldEnergy newEnergy beta
  let r ← random
  return r < acceptance

def mcRun (beta : Float) (nSteps : Nat) (maxDisp : Float := 0.5) : StateM RngState (Array Float × Array Float) := do
  let initPos := initPositionHarmonic
  let initEng := harmonicEnergy initPos beta

  let rec loop (stepsLeft : Nat) (pos eng : Float)
               (positions energies : Array Float) : StateM RngState (Array Float × Array Float) := do
    match stepsLeft with
    | 0 => return (positions, energies)
    | n + 1 =>
      let newPosition ← mcAttemptTrans pos maxDisp
      let newEnergy := harmonicEnergy newPosition beta
      let accepted ← mcAccept eng newEnergy beta

      let (nextPos, nextEng) :=
        if accepted then (newPosition, newEnergy) else (pos, eng)

      loop n nextPos nextEng (positions.push nextPos) (energies.push nextEng)

  loop nSteps initPos initEng #[] #[]

/-- The high-level wrapper to run the entire simulation and print the results -/
def metropolisHastings (seed nSteps : Nat) (maxDisp : Float := 0.5) (numBlocks : Nat := 100) (equil : Nat := 1000) : IO Unit := do
  let initialRng := mkStdGen seed
  let (beta, rng1) := (uniform 1.0 2.0).run initialRng

  let ((positions, energies), _) := (mcRun beta nSteps maxDisp).run rng1

  let posStats := computeStats positions numBlocks equil
  let engStats := computeStats energies numBlocks equil

  IO.println s!"=== MCMC SIMULATION STATISTICS ({nSteps} steps) ==="
  IO.println s!"Beta Parameter : {formatPrecision beta 16}"
  IO.println s!"Expected Energy: {formatPrecision (0.5 / beta) 17}"
  IO.println "----------------------------------------------------"
  IO.println s!"POSITIONS:"
  IO.println s!"  Mean               : {formatPrecision posStats.mean 19}"
  IO.println s!"  Std Error (Block)  : {formatPrecision posStats.stdErr 19}"
  IO.println s!"  Std Deviation      : {formatPrecision posStats.stdDev 16}"
  IO.println s!"  Range [Min, Max]   : [{formatPrecision posStats.minVal 14}, {formatPrecision posStats.maxVal 16}]"
  IO.println "----------------------------------------------------"
  IO.println s!"ENERGIES:"
  IO.println s!"  Mean               : {formatPrecision engStats.mean 16}"
  IO.println s!"  Std Error (Block)  : {formatPrecision engStats.stdErr 19}"
  IO.println s!"  Std Deviation      : {formatPrecision engStats.stdDev 16}"
  IO.println s!"  Range [Min, Max]   : [{formatPrecision engStats.minVal 15}, {formatPrecision engStats.maxVal 15}]"
