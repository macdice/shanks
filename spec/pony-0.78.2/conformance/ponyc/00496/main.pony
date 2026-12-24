class Foo
  let _x: USize
  let _f: {(): USize}
  new create() =>
    _x = 42
    _f = {() => _x }