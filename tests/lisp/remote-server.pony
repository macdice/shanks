use "net"
use "remote"

actor Counter
  var _n: I64 = 0
  let _remote: RemoteServer
  new create(remote: RemoteServer) => _remote = remote
  be inc(by: I64) =>
    _n = _n + by
    _remote.publish("count", _n)
  be scale(factor: F32, label: String) =>
    _n = (_n.f32() * factor).i64()
    _remote.publish(label, _n)
  be get(reply: RemoteReply) => reply(_n)

actor Main
  new create(env: Env) =>
    let remote = RemoteServer(TCPListenAuth(env.root), "127.0.0.1", "47878", env.out)
    let counter = Counter(remote)
    // Written by shanks-remote-insert-exposure.
    remote.expose("counter", "inc", "by: I64",
      {(args: RemoteArgs, reply: RemoteReply) ? => counter.inc(args.i64(0)?) } val)
    remote.expose("counter", "scale", "factor: F32, label: String",
      {(args: RemoteArgs, reply: RemoteReply) ? => counter.scale(args.f64(0)?.f32(), args.string(1)?) } val)
    remote.expose("counter", "get", "reply",
      {(args: RemoteArgs, reply: RemoteReply) => counter.get(reply) } val)
