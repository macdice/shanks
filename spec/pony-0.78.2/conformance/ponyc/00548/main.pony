class Foo7a[A : U32]
  fun run() => test((79, 1032))
  fun test(a: (U8, (String | A)) ) => true
