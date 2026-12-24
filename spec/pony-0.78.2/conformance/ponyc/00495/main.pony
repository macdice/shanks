class Foo
  let _x: USize
  let _f: {(): USize}
  new create() =>
    _f = {() => _x + 1 }
    _x = 42