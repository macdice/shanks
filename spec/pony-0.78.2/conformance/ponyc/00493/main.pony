class Foo
  let _x: USize
  let _f: {(): USize}
  new create() =>
    _f = {()(_x) => _x }
    _x = 42