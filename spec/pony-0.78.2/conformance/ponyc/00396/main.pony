actor Actor
  be apply() => None
class Foo
  let a: Actor = Actor
  fun _final() =>
    a.>apply()