trait T[X: T[X] #any]
  fun tag m(): X
class val C is T[C]
  fun tag m(): C => C.create()
actor Main
  new create(env: Env) =>
    let f = {[A, B](x': A, y': B) =>
      var x = x'
      var y = y'
      iftype A <: T[A] then
        iftype B <: T[B] then
          x = x.m()
          y = y.m()
        end
      end}
    f[C, C](C, C)