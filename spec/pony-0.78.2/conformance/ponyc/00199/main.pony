primitive Foo
  fun apply(prec: USize = (-1).abs()): USize => prec
actor Main
  new create(env: Env) =>
    Foo~apply()