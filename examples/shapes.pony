interface Shape
  fun area(): F64
  fun name(): String

class Circle is Shape
  let _r: F64
  new create(r: F64) => _r = r
  fun area(): F64 => F64.pi() * _r * _r
  fun name(): String => "circle"

class Rect is Shape
  let _w: F64
  let _h: F64
  new create(w: F64, h: F64) => (_w, _h) = (w, h)
  fun area(): F64 => _w * _h
  fun name(): String => "rectangle"

actor Main
  new create(env: Env) =>
    let shapes: Array[Shape] = [Circle(1); Rect(2, 3); Circle(0.5)]
    var total: F64 = 0
    for s in shapes.values() do
      env.out.print(s.name() + ": " + s.area().string())
      total = total + s.area()
    end
    env.out.print("total: " + total.string())
