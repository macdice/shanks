use "collections"

interface Op
  fun apply(a: I64, b: I64): I64

class Adder
  let _n: I64
  new create(n: I64) => _n = n
  fun add(x: I64): I64 => x + _n

actor Main
  new create(env: Env) =>
    let add = {(a: I64, b: I64): I64 => a + b}
    env.out.print(add(2, 3).string())
    let ops: Array[(String, Op)] = [("mul", {(a: I64, b: I64): I64 => a * b}); ("sub", {(a, b) => a - b})]
    for (name, op) in ops.values() do
      env.out.print(name + " " + op(7, 3).string())
    end
    var counter: U32 = 10
    let get = {()(counter): U32 => counter}
    counter = 20
    env.out.print(get().string())                  // captured by value: 10
    let mk = {(n: U32): {(U32): U32} => {(x: U32)(n): U32 => x + n}}
    env.out.print(mk(5)(100).string())
    let a = Adder(40)
    let f = a~add()
    env.out.print(f(2).string())
    let greeting = "hello"
    let obj = object
      let extra: String = "!"
      fun shout(): String => greeting.upper() + extra
    end
    env.out.print(obj.shout())
    let it = object is Iterator[U32]
      var _i: U32 = 0
      fun ref has_next(): Bool => _i < 3
      fun ref next(): U32 => _i = _i + 1
    end
    for x in it do env.out.print("it " + x.string()) end
    let total = Array[U32].>push(1).>push(2).>push(3)
    env.out.print(total.size().string())
    let words = ["a"; "bb"; "ccc"]
    let lengths = Array[USize]
    for w in words.values() do lengths.push(w.size()) end
    env.out.print(" ".join(lengths.values()))
    // A local lambda with type parameters, given type arguments.
    let same = {[A](x: A): A => x}
    env.out.print(same[String]("typed"))
