class Vec
  let x: F64
  let y: F64
  new create(x': F64, y': F64) => x = x'; y = y'
  fun add(o: Vec): Vec => Vec(x + o.x, y + o.y)
  fun dot(o: Vec): F64 => (x * o.x) + (y * o.y)

actor Main
  new create(env: Env) =>
    var acc = Vec(0, 0)
    var d: F64 = 0
    for i in Range[USize].till(0, 100000) do
      let v = Vec(i.f64(), 1)
      acc = acc + v
      d = d + acc.dot(v)
    end
    env.out.print(acc.x.string() + " " + d.string())
