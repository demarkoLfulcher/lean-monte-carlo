-- Main.lean
import Mcmc

def main : IO Unit := do
  -- Parameters: seed, nSteps, maxDisp, numBlocks, equil
  metropolisHastings 43279857 1000000 0.5 100 1000
