class Vec
  let x: F64
  let y: F64
  new create(x': F64, y': F64) =>
    x = x'
    y = y'
  fun add(o: Vec): Vec =>
    Vec(x + o.x, y + o.y)

actor Counter
  var _n: U32 = 0
  let _out: OutStream
  new create(out: OutStream) => _out = out
  be inc(by: U32) =>
    _n = _n + by
    _out.print("count " + _n.string())

actor Main
  new create(env: Env) =>
    let a = Vec(1, 2)
    let b = a.add(Vec(3, 4))
    let c = Counter(env.out)
    c.inc(5)
    c.inc(7)
    env.out.print(b.x.string())
