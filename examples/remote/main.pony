"""
A program that lets a remote shell look at and drive it.

Run it (with ponyc, or `./shanks examples/remote`), then in Emacs:
M-x shanks-remote-connect RET localhost RET 7878 RET, and try

    counter.inc(5)
    counter.get()
    log.say("hello")
"""
use "net"
use "remote"
use "time"

actor Counter
  var _n: I64 = 0
  let _remote: RemoteServer

  new create(remote: RemoteServer) =>
    _remote = remote

  be inc(by: I64) =>
    _n = _n + by
    _remote.publish("count", _n)

  be reset() =>
    _n = 0
    _remote.publish("count", _n)

  be get(reply: RemoteReply) =>
    reply(_n)

actor Log
  let _out: OutStream

  new create(out: OutStream) =>
    _out = out

  be say(text: String) =>
    _out.print("said: " + text)

  be shout(text: String, times: USize) =>
    var i: USize = 0
    while i < times do
      _out.print(text.upper())
      i = i + 1
    end

actor Main
  new create(env: Env) =>
    let remote = RemoteServer(TCPListenAuth(env.root), "127.0.0.1", "7878", env.out)
    let counter = Counter(remote)
    let log = Log(env.out)
    remote.expose("counter", "inc", "by: I64",
      {(args: RemoteArgs, reply: RemoteReply) ? => counter.inc(args.i64(0)?) } val)
    remote.expose("counter", "reset", "",
      {(args: RemoteArgs, reply: RemoteReply) => counter.reset() } val)
    remote.expose("counter", "get", "reply",
      {(args: RemoteArgs, reply: RemoteReply) => counter.get(reply) } val)
    remote.expose("log", "say", "text: String",
      {(args: RemoteArgs, reply: RemoteReply) ? => log.say(args.string(0)?) } val)
    remote.expose("log", "shout", "text: String, times: USize",
      {(args: RemoteArgs, reply: RemoteReply) ? =>
        log.shout(args.string(0)?, args.u64(1)?.usize()) } val)
