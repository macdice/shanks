use "collections"
actor Main
  new create(env: Env) =>
    let counts = Map[String, USize]
    let words = ["apple"; "banana"; "cherry"; "date"; "elder"]
    for i in Range.till(0, 40000) do
      let w = try words(i % words.size())? else "" end
      counts(w) = counts.get_or_else(w, 0) + 1
    end
    var s = String
    for i in Range.till(0, 20000) do
      s.append(i.string())
    end
    let arr = Array[USize]
    for i in Range.till(0, 50000) do arr.push((i * 7919) % 1000) end
    var total: USize = 0
    for v in arr.values() do total = total + v end
    env.out.print(counts.size().string() + " " + s.size().string() + " " + total.string())
