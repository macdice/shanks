trait Named
  fun name(): String
  fun hello(): String => "Hello, " + name()

interface Shape
  fun area(): F64
  fun describe(): String => "a shape of area " + area().string()

class Dog is Named
  fun name(): String => "Dog"

class Cat is Named
  fun name(): String => "Cat"
  fun hello(): String => "Meow from " + name()

class Square
  let side: F64
  new create(side': F64) => side = side'
  fun area(): F64 => side * side

class Circle is Shape
  let r: F64
  new create(r': F64) => r = r'
  fun area(): F64 => 3 * r * r

primitive Red
primitive Green
primitive Blue
type Colour is (Red | Green | Blue)

primitive ColourName
  fun apply(c: Colour): String =>
    match c
    | Red => "red"
    | Green => "green"
    | Blue => "blue"
    end

actor Main
  new create(env: Env) =>
    let named: Array[Named] = [Dog; Cat]
    for n in named.values() do
      env.out.print(n.hello())
    end
    // Square never says it is a Shape: interfaces are structural.
    let shapes: Array[Shape] = [Square(2); Circle(1)]
    for s in shapes.values() do
      env.out.print(s.area().string())
    end
    env.out.print(Circle(2).describe())
    for c in [as Colour: Red; Green; Blue].values() do
      env.out.print(ColourName(c))
    end
    let things: Array[(String | U32 | None | Named)] = ["str"; U32(7); None; Dog]
    for t in things.values() do
      let d = match t
        | let s: String => "String " + s
        | let u: U32 if u > 5 => "big U32 " + u.string()
        | let u: U32 => "small U32"
        | None => "None"
        | let n: Named => "Named " + n.name()
        end
      env.out.print(d)
    end
    match (U32(1), "two")
    | (1, let s: String) => env.out.print("tuple " + s)
    end
    try
      let x: (String | None) = None
      (x as String).size()
      env.out.print("not reached")
    else
      env.out.print("as failed")
    end
    env.out.print(if Red is Red then "same" else "different" end)
    env.out.print((Red is Blue).string())
