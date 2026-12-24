primitive Bar
  fun foo[A: Any val](a: Array[A] val, b: Array[A] val) => None
actor Main
  new create(env: Env) =>
    Bar.foo(recover val [as U8: U8(1)] end,             recover val [as String val: "hello"] end)
