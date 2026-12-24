type Pair is OtherPair
type OtherPair is (U64, U64)
actor Main
  new create(env: Env) =>
    let p: Pair = (1, 2)
    (let a, let b) = p
    let other: Pair = (a, b)