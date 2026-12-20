actor Main
  new create(env: Env) =>
    env.out.print(fib(25).string())
  fun fib(n: U64): U64 => if n < 2 then n else fib(n - 1) + fib(n - 2) end
