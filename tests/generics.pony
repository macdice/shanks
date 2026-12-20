class Box[A]
  var _value: A
  new create(value: A) => _value = value
  fun get(): this->A => _value
  fun ref set(value: A): A^ => _value = value

class Pair[A, B]
  let first: A
  let second: B
  new create(a: A, b: B) => (first, second) = (a, b)

primitive Max[A: Comparable[A] val]
  fun apply(a: A, b: A): A => if a > b then a else b end

primitive Utils
  fun first[T](xs: Array[T] box): T ? => xs(0)?
  fun sum[T: (Integer[T] val & Unsigned)](xs: Array[T] box): T =>
    var total: T = 0
    for x in xs.values() do total = total + x end
    total

actor Main
  new create(env: Env) =>
    let b = Box[U8](250)
    b.set(b.get() + 10)
    env.out.print(b.get().string())
    let s = Box[String]("hi")
    let old = s.set("there")
    env.out.print(old + " " + s.get())
    let p = Pair[String, I32]("x", -3)
    env.out.print(p.first + p.second.string())
    env.out.print(Max[U32](3, 9).string())
    env.out.print(Max[String]("apple", "pear"))
    try env.out.print(Utils.first[String](["z"; "y"])?) end
    env.out.print(Utils.sum[U8]([200; 100]).string())
