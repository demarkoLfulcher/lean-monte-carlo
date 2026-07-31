-- Stats.lean

structure Stats where
  mean     : Float
  stdErr   : Float  
  stdDev   : Float  
  minVal   : Float
  maxVal   : Float
  deriving Inhabited, Repr

partial def pairwiseSumAux (arr : Array Float) (start stop : Nat) (blockSize : Nat := 128) : Float :=
  let len := stop - start
  if len == 0 then
    0.0
  else if len <= blockSize then
    let rec loop (idx : Nat) (acc : Float) : Float :=
      if idx < stop then
        loop (idx + 1) (acc + arr[idx]!)
      else
        acc
    loop start 0.0
  else
    let mid := start + len / 2
    let leftSum  := pairwiseSumAux arr start mid blockSize
    let rightSum := pairwiseSumAux arr mid stop blockSize
    leftSum + rightSum

def pairwiseSum (arr : Array Float) (blockSize : Nat := 128) : Float :=
  pairwiseSumAux arr 0 arr.size blockSize

def pairwiseMean (arr : Array Float) (blockSize : Nat := 128) : Float :=
  if arr.isEmpty then 0.0
  else pairwiseSum arr blockSize / Float.ofNat arr.size

def pairwiseStd (arr : Array Float) (meanVal : Float) (blockSize : Nat := 128) : Float :=
  if arr.isEmpty then 0.0
  else
    let sqDiffs := arr.map (fun x => let dx := x - meanVal; dx * dx)
    let variance := pairwiseSum sqDiffs blockSize / Float.ofNat arr.size
    Float.sqrt variance

def computeStats (values : Array Float) (numBlocks : Nat := 100) (equil : Nat := 1000) : Stats :=
  let production := values.extract equil values.size
  if production.isEmpty then
    ⟨0.0, 0.0, 0.0, 0.0, 0.0⟩
  else
    let totalMean := pairwiseMean production 128
    let stdDev    := pairwiseStd production totalMean 128

    let minVal := production.foldl (fun m x => if x < m then x else m) production[0]!
    let maxVal := production.foldl (fun m x => if x > m then x else m) production[0]!

    let blockSize := production.size / numBlocks
    if blockSize == 0 || numBlocks == 0 then
      ⟨totalMean, 0.0, stdDev, minVal, maxVal⟩
    else
      let blockMeans := (Array.range numBlocks).map fun i =>
        let startIdx := i * blockSize
        let stopIdx := if i == numBlocks - 1 then production.size else (i + 1) * blockSize
        let block := production.extract startIdx stopIdx
        pairwiseMean block 128

      let bmMean := pairwiseMean blockMeans 128
      let bmStd  := pairwiseStd blockMeans bmMean 128
      let stdErr := bmStd / Float.sqrt (Float.ofNat numBlocks)

      ⟨totalMean, stdErr, stdDev, minVal, maxVal⟩
