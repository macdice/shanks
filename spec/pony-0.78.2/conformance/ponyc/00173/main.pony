trait T
class C is T
actor Main
  fun a[A: T]() ? =>
    iftype A <: C then
      return
    else
      error
    end
  new create(env: Env) =>
    try a[C]()? end