class Foo9c
  fun test(q: Array[String], r: Bool): U64 =>
    for x in q.values() do
      if r then 3 else 4 end
    else
      0
    end
