class Bar
  fun ref mut_method(): USize => 0
class Foo
  let _data: Bar
  new create() => _data = Bar
  fun box _test(): {(): USize} =>
    {()(_data): USize => _data.mut_method()}