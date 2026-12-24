trait T1
trait T2
class C1 is T1
class C2 is T2
actor Main
  new create(env: Env) =>
    foo[C1, C2]()
  fun foo[A: T1, B: T2]() =>
    iftype (A, B) <: (C1, C2, C1) then
      None
    end