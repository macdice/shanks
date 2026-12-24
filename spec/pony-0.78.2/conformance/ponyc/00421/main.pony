trait T[X]
  fun tag m(): X
class val C is T[D]
  fun tag m(): D => D.create()
class val D is T[C]
  fun tag m(): C => C.create()
actor Main
  new create(env: Env) =>
    foo[C,D](C, D)
  fun foo[A, B](x': A, y': B) =>
    var x = x'
    var y = y'
    iftype (A, B) <: (T[B], T[A]) then
      x = y.m()
      y = x.m()
    end