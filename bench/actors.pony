actor Counter
  var n: U64 = 0
  be inc() => n = n + 1
  be report(main: Main) => main.done(n)

actor Main
  let _env: Env
  new create(env: Env) =>
    _env = env
    let c = Counter
    var i: U64 = 0
    while i < 100000 do c.inc(); i = i + 1 end
    c.report(this)
  be done(n: U64) => _env.out.print(n.string())
