class Lines is InputNotify
  let _out: OutStream
  var _buffer: String ref = String
  var _count: USize = 0
  new iso create(out: OutStream) => _out = out
  fun ref apply(data: Array[U8] iso) =>
    _buffer.append(consume data)
    try
      while true do
        let nl = _buffer.find("\n")?
        let line = _buffer.substring(0, nl)
        _buffer.cut_in_place(0, nl + 1)
        _count = _count + 1
        _out.print(_count.string() + ": " + line.upper())
      end
    end
  fun ref dispose() => _out.print("done after " + _count.string() + " lines")

actor Main
  new create(env: Env) =>
    env.input(recover Lines(env.out) end)
