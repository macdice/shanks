use "promises"

class Node
  let value: I64
  let next: (Node | None)
  new create(value': I64, next': (Node | None) = None) =>
    value = value'
    next = next'

primitive LinkedList
  fun sum(n: (Node | None)): I64 =>
    match n
    | let node: Node => node.value + sum(node.next)
    | None => 0
    end
  fun string(n: (Node | None)): String =>
    var out = String
    var cur = n
    while true do
      match cur
      | let node: Node =>
        out.append(node.value.string() + " ")
        cur = node.next
      else
        break
      end
    end
    out

primitive Add
  fun apply(a: U32, b: U32): U32 => a + b

trait Animal
  fun sound(): String
  fun speak(times: USize = 2): String => " ".join(Array[String].init(sound(), times).values())

class Cow is Animal
  fun sound(): String => "moo"

actor Doubler
  be double(n: U64, p: Promise[U64]) => p(n * 2)

actor Main
  let _env: Env
  new create(env: Env) =>
    _env = env
    let list = Node(1, Node(2, Node(3)))
    env.out.print(LinkedList.sum(list).string() + " / " + LinkedList.string(list))
    env.out.print(Add(2, 3).string())
    env.out.print(Cow.speak() + " | " + Cow.speak(3))
    var maybe: (U32 | None) = None
    env.out.print(match maybe | None => "nothing" | let u: U32 => u.string() end)
    maybe = 250
    match maybe
    | let u: U32 => env.out.print((u + 10).string())
    end
    let nothing = try error end
    env.out.print((nothing is None).string())
    let s = "Pony"
    var total: U32 = 0
    for b in s.values() do total = total + b.u32() end
    env.out.print(total.string())
    let str: String ref = String
    let moved = consume str
    moved.append("moved")
    env.out.print(moved)
    let p = Promise[U64]
    p.next[None]({(v: U64) => _env.out.print("promised " + v.string())})
    Doubler.double(21, p)
    let fns = Array[{(I64): I64} val]
    for k in Range[I64].till(1, 4) do
      fns.push({(x: I64)(k): I64 => x * k})
    end
    var acc: I64 = 1
    for f in fns.values() do acc = f(acc) end
    env.out.print("acc " + acc.string())
    env.out.print(describe(Cow) + " " + describe(U8(3)) + " " + describe("x"))

  fun describe(x: Any): String =>
    match x
    | let a: Animal => "animal"
    | let n: (U8 | U16) => "small number"
    | let st: Stringable => "stringable"
    else
      "other"
    end
