trait Foo
  be run()
actor Bar is Foo
  be run() => None
  fun foo(run: U32) => None