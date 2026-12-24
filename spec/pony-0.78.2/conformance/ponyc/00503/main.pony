class Bar
  fun val_method(): USize => 0
class Foo
  let _data: Bar
  new create() => _data = Bar
  fun val _test(): {(): USize} =>
    {()(_data): USize => _data.val_method()}