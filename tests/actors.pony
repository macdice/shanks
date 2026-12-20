use "collections"

actor Counter
  var _count: U64 = 0
  let _out: OutStream

  new create(out: OutStream) =>
    _out = out

  be increment(by: U64) =>
    _count = _count + by

  be report(reply: Main) =>
    reply.result(_count)

actor Pinger
  let _name: String
  let _main: Main
  new create(name: String, main: Main) =>
    _name = name
    _main = main
  be ping(n: U32) =>
    if n > 0 then
      _main.log(_name + " " + n.string())
      ping(n - 1)
    end

actor Main
  let _env: Env

  new create(env: Env) =>
    _env = env
    let c = Counter(env.out)
    for i in Range[U64].through(1, 100) do
      c.increment(i)
    end
    c.report(this)
    let a = Pinger("a", this)
    a.ping(2)

  be result(n: U64) =>
    _env.out.print("count: " + n.string())

  be log(s: String) =>
    _env.out.print(s)
