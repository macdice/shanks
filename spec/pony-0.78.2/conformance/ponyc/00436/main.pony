trait T
class C is T
  fun tag c() => None
actor Main
  new create(env: Env) =>
    foo[C](C)
  fun foo[A](x: A) =>
    iftype A <: T then
      iftype A <: C then
        x.c()
      end
    end