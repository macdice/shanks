use "collections"

actor Main
  new create(env: Env) =>
    var i: U32 = 0
    let w = while i < 5 do
      i = i + 1
      if i == 2 then continue end
      if i == 4 then break i * 100 end
      i
    else
      0
    end
    env.out.print("while gave " + w.string())
    var n: U32 = 0
    repeat n = n + 3 until n > 10 end
    env.out.print("repeat " + n.string())
    let x = if n > 100 then "big" elseif n > 10 then "medium" else "small" end
    env.out.print(x)
    let e = for k in [as U8: 1; 2; 3].values() do k * 2 else 0 end
    env.out.print("for gave " + e.string())
    let none_loop = for k in Array[U8].values() do k else 7 end
    env.out.print("empty for gave " + none_loop.string())
    var found = false
    for (idx, v) in ["a"; "b"; "c"].pairs() do
      if v == "b" then found = true; env.out.print("b at " + idx.string()) end
    end
    let t = (1, ("two", 3.5))
    (let one, (let two, let three)) = t
    env.out.print(one.string() + two + three.string())
    env.out.print(t._2._1)
    var a: I32 = 1
    var b: I32 = 2
    (a, b) = (b, a)
    env.out.print(a.string() + b.string())
    let nested = recover val
      let s = String
      s.append("re")
      s.append("covered")
      s
    end
    env.out.print(nested)
    env.out.print(classify(0) + classify(5) + classify(-5))
    var fizz = String
    for k in Range[U32].through(1, 15) do
      fizz.append(
        if (k % 15) == 0 then "FizzBuzz"
        elseif (k % 3) == 0 then "Fizz"
        elseif (k % 5) == 0 then "Buzz"
        else k.string()
        end)
      fizz.append(" ")
    end
    env.out.print(fizz)
    env.out.print(fib(20).string())
    ifdef windows then env.out.print("windows") else env.out.print("not windows") end

  fun classify(n: I32): String =>
    match n
    | 0 => "zero "
    | let p: I32 if p > 0 => "positive "
    else
      "negative"
    end

  fun fib(n: U64): U64 => if n < 2 then n else fib(n - 1) + fib(n - 2) end
