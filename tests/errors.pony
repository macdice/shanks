class Stack
  let _items: Array[U32] = Array[U32]
  fun ref push(x: U32) => _items.push(x)
  fun ref pop(): U32 ? => _items.pop()?

primitive Parse
  fun apply(s: String): I64 ? =>
    if s == "" then error end
    s.i64()?

actor Main
  new create(env: Env) =>
    let s = Stack
    s.push(1)
    s.push(2)
    try
      env.out.print(s.pop()?.string())
      env.out.print(s.pop()?.string())
      env.out.print(s.pop()?.string())
    else
      env.out.print("empty")
    end
    for input in ["12"; ""; "x9"; "-40"].values() do
      let r = try Parse(input)?.string() else "bad: '" + input + "'" end
      env.out.print(r)
    end
    try
      env.out.print("body")
      error
    else
      env.out.print("else")
    then
      env.out.print("then")
    end
    let arr = [as U8: 1; 2; 3]
    let v = try arr(10)? else 99 end
    env.out.print(v.string())
    env.out.print(f().string())

  fun f(): U32 =>
    try
      return 1
    then
      None
    end
    2
