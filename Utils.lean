

abbrev RngState := StdGen


def uniform (lo hi : Float) : StateM RngState Float := do
  let gen ← get
  let (n, gen') := RandomGen.next gen
  set gen'
  let (minVal, maxVal) := RandomGen.range gen
  let range := (maxVal - minVal).toFloat
  let val := (n - minVal).toFloat / range
  return lo + val * (hi - lo)

def random : StateM RngState Float := uniform 0.0 1.0

def formatPrecision (x : Float) (precision : Nat := 15) : String :=
  if x == 0.0 then "0.0"
  else
    let absX := Float.abs x
    if absX < 1e-4 || absX >= 1e15 then
      let exp := Float.floor (Float.log10 absX)
      let mantissa := x / (10.0 ^ exp)
      let expAbsNat := (Float.abs exp).toUInt64.toNat
      let expSign := if exp < 0.0 then "-" else ""
      s!"{mantissa}e{expSign}{expAbsNat}"
    else
      let sign := if x < 0.0 then "-" else ""
      let intPart := Float.floor absX
      let fracPart := absX - intPart
      let scale := 10.0 ^ (Float.ofNat precision)
      let scaledFrac := Float.round (fracPart * scale)
      let fracNat := scaledFrac.toUInt64.toNat
      let intNat := intPart.toUInt64.toNat
      let fracStr := toString fracNat
      let leadingZeros := String.ofList (List.replicate (precision - fracStr.length) '0')
      s!"{sign}{intNat}.{leadingZeros}{fracStr}"
