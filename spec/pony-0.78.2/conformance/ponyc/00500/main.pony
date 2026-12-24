class Bar
  fun val_method(): USize => 0
class Foo
  var _data: Bar
  new create() => _data = Bar
  fun box _test(): {(): USize} =>
    {()(_data): USize => _data.val_method()}