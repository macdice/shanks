use "collections"
use "itertools"

class val Name is (Hashable & Equatable[Name])
  let s: String
  new val create(s': String) => s = s'
  fun hash(): USize => s.hash()
  fun eq(that: Name box): Bool => s == that.s

actor Main
  new create(env: Env) =>
    let ages = Map[String, U32]
    ages("alice") = 30
    ages("bob") = 25
    ages.update("carol", 41)
    try env.out.print(ages("bob")?.string()) end
    env.out.print(ages.size().string())
    env.out.print(ages.contains("dave").string())
    env.out.print(ages.get_or_else("dave", 0).string())
    try ages.remove("bob")? end
    for (k, v) in ages.pairs() do
      env.out.print(k + "=" + v.string())
    end
    let objkeys = Map[Name, U8]
    objkeys(Name("x")) = 1
    try env.out.print(objkeys(Name("x"))?.string()) end
    let set = Set[I64]
    for x in [as I64: 3; 1; 3; 2; 1].values() do set.set(x) end
    env.out.print(set.size().string() + " " + set.contains(2).string())
    let arr = [as I64: 5; 3; 9; 1]
    Sort[Array[I64], I64](arr)
    env.out.print(", ".join(arr.values()))
    arr.reverse_in_place()
    env.out.print(", ".join(arr.values()))
    try env.out.print(arr.find(9)?.string()) end
    env.out.print(arr.contains(3).string())
    let doubled = Iter[I64](arr.values()).map[I64]({(x) => x * 2}).collect(Array[I64])
    env.out.print(", ".join(doubled.values()))
    let evens = Iter[I64](Range[I64].till(0, 10)).filter({(x) => (x % 2) == 0})
    env.out.print(" ".join(evens))
    let total = Iter[I64](Range[I64].through(1, 10)).fold[I64](0, {(acc, x) => acc + x})
    env.out.print(total.string())
    for (i, w) in Iter[String](["a"; "b"].values()).enum() do
      env.out.print(i.string() + ":" + w)
    end
    let zipped = Iter[U8]([1; 2; 3].values()).zip[String](["x"; "y"; "z"].values())
    for (n, l) in zipped do env.out.print(l + n.string()) end
    for i in Range[I32].through(5, 0, 2) do env.out.print("down " + i.string()) end
    let list = List[String]
    list.push("b")
    list.unshift("a")
    env.out.print(", ".join(list.values()))
    let a2 = Array[U32].init(7, 3)
    env.out.print(", ".join(a2.values()))
    try a2(1)? = 8 end
    env.out.print(", ".join(a2.values()) + " " + a2.size().string())
    env.out.print(", ".join(a2.slice(1, 3).values()))
