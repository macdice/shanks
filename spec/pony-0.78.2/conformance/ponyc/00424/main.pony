trait T[X: T[X] #any]
  fun tag m(): X
class val C is T[C]
  fun tag m(): C => C.create()
actor Main
  new create(env: Env) =>
    let outer = {() =>
      let inner = {[A](x': A) =>
        var x = x'
        iftype A <: T[A] then
          x = x.m()
        end}
      inner[C](C)}
    outer()