class Point
  let x: I64
  let y: I64

  new create(x': I64, y': I64) =>
    x = x'
    y = y'

  new origin() =>
    x = 0
    y = 0

  fun add(that: Point): Point => Point(x + that.x, y + that.y)
  fun eq(that: Point): Bool => (x == that.x) and (y == that.y)
  fun string(): String => "(" + x.string() + ", " + y.string() + ")"

class Counter
  var _n: U32 = 0
  fun ref bump(by: U32 = 1): U32 =>
    _n = _n + by
    _n
  fun count(): U32 => _n

class Greeter
  let _greeting: String
  new create(greeting: String = "Hello") => _greeting = greeting
  fun greet(name: String, punct: String = "!"): String =>
    _greeting + ", " + name + punct

actor Main
  new create(env: Env) =>
    let p = Point(1, 2) + Point(3, 4)
    env.out.print(p.string())
    env.out.print((p == Point(4, 6)).string())
    env.out.print((p != Point(4, 6)).string())
    env.out.print(Point.origin().string())
    let c = Counter
    c.bump()
    c.bump(10)
    env.out.print(c.bump(where by = 100).string())
    env.out.print(c.count().string())
    env.out.print(Greeter.greet("world"))
    env.out.print(Greeter("Hi").greet("Pony" where punct = "?"))
    // Assignment returns the old value.
    var a: U8 = 1
    var b: U8 = 2
    a = b = a
    env.out.print(a.string() + " " + b.string())
