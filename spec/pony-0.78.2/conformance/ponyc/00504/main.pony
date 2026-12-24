interface Sizable
  fun size_of(): USize
class Bar
  fun val_method(): USize => 0
class Foo
  let _data: Bar
  new create() => _data = Bar
  fun box _test(): Sizable =>
    object is Sizable
      fun size_of(): USize => _data.val_method()
    end