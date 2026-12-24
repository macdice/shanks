class Foo
class Maker[A: Foo ref]
  fun make(y: A) =>
    A.create() is y