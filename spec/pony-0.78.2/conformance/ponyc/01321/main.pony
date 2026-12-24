class C1
class C2
class C3
class C4
type Big is
  ( (C1 | C2 | C3 | C4)
  , (C1 | C2 | C3 | C4)
  , (C1 | C2 | C3 | C4)
  , (C1 | C2 | C3 | C4)
  , (C1 | C2 | C3 | C4) )
type Target is
  ( (C1, C1, C1, C1, C1)
  | (C2, C2, C2, C2, C2) )
primitive P
  fun apply(x: Big): Target =>
    x