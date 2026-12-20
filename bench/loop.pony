actor Main
  new create(env: Env) =>
    var sum: U64 = 0
    var i: U64 = 0
    while i < 500000 do
      sum = sum + (i % 7)
      i = i + 1
    end
    env.out.print(sum.string())
