"""
# Remote

Lets a program outside a Pony program send messages to chosen actors in
it, over TCP, and lets the program send events back.  The program
decides what to expose: Pony has no reflection, so each behaviour that
may be called from outside is registered with a function that turns the
arguments of a request into a call.

```pony
use "net"
use "remote"

actor Counter
  var _n: I64 = 0
  be inc(by: I64) => _n = _n + by
  be get(reply: RemoteReply) => reply(_n)

actor Main
  new create(env: Env) =>
    let counter = Counter
    let remote = RemoteServer(TCPListenAuth(env.root), "127.0.0.1", "7878", env.out)
    remote.expose("counter", "inc", "by: I64",
      {(args: RemoteArgs, reply: RemoteReply) ? => counter.inc(args.i64(0)?) } val)
    remote.expose("counter", "get", "reply",
      {(args: RemoteArgs, reply: RemoteReply) => counter.get(reply) } val)
```

Shanks's `M-x shanks-remote-connect` is a shell for such programs: it
lists the exposed actors and sends what you type to them.  Shanks can
also write the `expose` calls for you (`M-x shanks-remote-insert-exposure`).

## The protocol

Requests and responses are lines of UTF-8 text, so the protocol can be
used from anything, `nc` included.  Values are written as Pony literals:
`42`, `-7`, `2.5`, `"text, with \\"escapes\\"\\n"`, `true`, `false`, `None`.

A client sends lines that start with an identifier of its choosing:

- `ID call ACTOR BEHAVIOUR VALUE...` calls a behaviour.  The server
  answers `ID ok`, or `ID error MESSAGE`.  A behaviour given a
  `RemoteReply` can answer any number of times later, with
  `ID reply VALUE`.  (A reply can arrive before the `ok`.)
- `ID list` lists what is exposed, one `ID behaviour ACTOR NAME(PARAMETERS)`
  line each, then `ID ok`.
- `ID ping` is answered by `ID ok pong`.

The server also sends lines that start with `*`: `* hello shanks-remote 1`
when a client connects, and `* event TOPIC VALUE` for each event the
program publishes with `RemoteServer.publish`.
"""

use "collections"
use "net"

type RemoteValue is (String | I64 | F64 | Bool | None)
  """
  A value sent to or from a remote client.
  """

interface val RemoteHandler
  """
  Turns the arguments of a request into a call.  Raises an error if the
  arguments are not what it needs.
  """
  fun apply(args: RemoteArgs, reply: RemoteReply) ?

class val RemoteArgs
  """
  The arguments of a request.
  """
  let _values: Array[RemoteValue] val

  new val create(values: Array[RemoteValue] val) =>
    _values = values

  fun size(): USize =>
    _values.size()

  fun apply(i: USize): RemoteValue ? =>
    _values(i)?

  fun string(i: USize): String ? =>
    _values(i)? as String

  fun bool(i: USize): Bool ? =>
    _values(i)? as Bool

  fun i64(i: USize): I64 ? =>
    _values(i)? as I64

  fun u64(i: USize): U64 ? =>
    let n = i64(i)?
    if n < 0 then error end
    n.u64()

  fun f64(i: USize): F64 ? =>
    match _values(i)?
    | let f: F64 => f
    | let n: I64 => n.f64()
    else
      error
    end

class val RemoteReply
  """
  Sends values back to the client that made a request.  Pass it to a
  behaviour that answers.
  """
  let _connection: _RemoteConnection
  let _id: String

  new val _create(connection: _RemoteConnection, id: String) =>
    _connection = connection
    _id = id

  fun apply(value: RemoteValue) =>
    _connection._reply(_id, value)

actor RemoteServer is TCPListenerActor
  """
  Listens for remote clients and runs their requests.
  """
  var _tcp_listener: TCPListener = TCPListener.none()
  let _server_auth: TCPServerAuth
  let _out: (OutStream | None)
  let _host: String
  let _port: String
  let _actors: Map[String, Array[(String, String, RemoteHandler)]] =
    Map[String, Array[(String, String, RemoteHandler)]]
  let _order: Array[String] = Array[String]
  let _connections: SetIs[_RemoteConnection] = SetIs[_RemoteConnection]

  new create(auth: TCPListenAuth, host: String, port: String,
    out: (OutStream | None) = None)
  =>
    """
    Listen on HOST and PORT.  If OUT is given, say there when the server
    is ready, or that it could not listen.
    """
    _server_auth = TCPServerAuth(auth)
    _out = out
    _host = host
    _port = port
    _tcp_listener = TCPListener(auth, host, port, this)

  be expose(actor_name: String, behaviour: String, parameters: String,
    handler: RemoteHandler)
  =>
    """
    Let clients call BEHAVIOUR on the actor they know as ACTOR_NAME.
    PARAMETERS describes the arguments for people, for example
    "by: I64"; HANDLER makes the call.
    """
    try
      _actors(actor_name)?.push((behaviour, parameters, handler))
    else
      let behaviours = Array[(String, String, RemoteHandler)]
      behaviours.push((behaviour, parameters, handler))
      _actors(actor_name) = behaviours
      _order.push(actor_name)
    end

  be publish(topic: String, value: RemoteValue) =>
    """
    Send an event to every connected client.
    """
    let line = recover val "* event " + topic + " " + _RemoteFormat(value) end
    for c in _connections.values() do
      c._send(line)
    end

  fun ref _listener(): TCPListener =>
    _tcp_listener

  fun ref _on_accept(fd: U32): _RemoteConnection =>
    _RemoteConnection(_server_auth, fd, this)

  fun ref _on_listening() =>
    match _out
    | let out: OutStream =>
      out.print("Remote access on " + _host + ":" + _port)
    end

  fun ref _on_listen_failure() =>
    match _out
    | let out: OutStream =>
      out.print("Remote access could not listen on " + _host + ":" + _port)
    end

  be _opened(c: _RemoteConnection) =>
    _connections.set(c)

  be _closed(c: _RemoteConnection) =>
    _connections.unset(c)

  be _call(c: _RemoteConnection, id: String, actor_name: String,
    behaviour: String, args: RemoteArgs)
  =>
    try
      (let parameters, let handler) = _find(actor_name, behaviour)?
      try
        handler(args, RemoteReply._create(c, id))?
        c._send(id + " ok")
      else
        c._send(id + " error wrong arguments for " + actor_name + "." +
          behaviour + "(" + parameters + ")")
      end
    else
      c._send(id + " error no behaviour " + actor_name + "." + behaviour)
    end

  be _list(c: _RemoteConnection, id: String) =>
    for a in _order.values() do
      try
        for (name, parameters, handler) in _actors(a)?.values() do
          c._send(id + " behaviour " + a + " " + name + "(" + parameters + ")")
        end
      end
    end
    c._send(id + " ok")

  fun _find(actor_name: String, behaviour: String): (String, RemoteHandler) ? =>
    for (name, parameters, handler) in _actors(actor_name)?.values() do
      if name == behaviour then return (parameters, handler) end
    end
    error

actor _RemoteConnection is (TCPConnectionActor & ServerLifecycleEventReceiver)
  var _tcp_connection: TCPConnection = TCPConnection.none()
  let _server: RemoteServer
  let _line: String ref = String

  new create(auth: TCPServerAuth, fd: U32, server: RemoteServer) =>
    _server = server
    _tcp_connection = TCPConnection.server(auth, fd, this, this)

  fun ref _connection(): TCPConnection =>
    _tcp_connection

  fun ref _on_started() =>
    _server._opened(this)
    _write("* hello shanks-remote 1")

  fun ref _on_start_failure(reason: StartFailureReason) =>
    None

  fun ref _on_closed() =>
    _server._closed(this)

  fun ref _on_received(data: Array[U8] iso): ReadAction =>
    let bytes: Array[U8] val = consume data
    for b in bytes.values() do
      if b == '\n' then
        let line: String val = _line.clone()
        _line.clear()
        _handle(line)
      elseif b != '\r' then
        _line.push(b)
      end
    end
    KeepReading

  be _send(line: String) =>
    _write(line)

  be _reply(id: String, value: RemoteValue) =>
    _write(id + " reply " + _RemoteFormat(value))

  fun ref _write(line: String) =>
    _tcp_connection.send(line + "\n")

  fun ref _handle(line: String) =>
    try
      let words = _RemoteWords(line)?
      if words.size() == 0 then return end
      (let id, _) = words(0)?
      (let command, _) = try words(1)? else ("", false) end
      match command
      | "call" =>
        (let actor_name, _) = words(2)?
        (let behaviour, _) = words(3)?
        let values = recover iso Array[RemoteValue] end
        var i: USize = 4
        while i < words.size() do
          values.push(_RemoteWords.value(words(i)?)?)
          i = i + 1
        end
        _server._call(this, id, actor_name, behaviour, RemoteArgs(consume values))
      | "list" =>
        _server._list(this, id)
      | "ping" =>
        _write(id + " ok pong")
      else
        _write(id + " error unknown command " + command)
      end
    else
      _write("* error cannot read: " + line)
    end

primitive _RemoteWords
  """
  Splits a request into words: (TEXT, QUOTED) for each.
  """
  fun apply(line: String): Array[(String, Bool)] ? =>
    let words = Array[(String, Bool)]
    let n = line.size()
    var i: USize = 0
    while i < n do
      let c = line(i)?
      if (c == ' ') or (c == '\t') then
        i = i + 1
      elseif c == '"' then
        let s = String
        var closed = false
        i = i + 1
        while i < n do
          let d = line(i)?
          i = i + 1
          if d == '"' then
            closed = true
            break
          elseif d == '\\' then
            let e = line(i)?
            i = i + 1
            let unescaped: U8 = match e
              | 'n' => 10
              | 't' => 9
              | 'r' => 13
              else e
              end
            s.push(unescaped)
          else
            s.push(d)
          end
        end
        if not closed then error end
        words.push((s.clone(), true))
      else
        let s = String
        while i < n do
          let d = line(i)?
          if (d == ' ') or (d == '\t') then break end
          s.push(d)
          i = i + 1
        end
        words.push((s.clone(), false))
      end
    end
    words

  fun value(word: (String, Bool)): RemoteValue ? =>
    """
    The value a word stands for.
    """
    (let text, let quoted) = word
    if quoted then return text end
    match text
    | "true" => true
    | "false" => false
    | "None" => None
    else
      if (not text.at("0x")) and (not text.at("-0x")) and
        (text.contains(".") or text.contains("e") or text.contains("E") or
          text.contains("nan") or text.contains("inf"))
      then
        text.f64()?
      else
        text.i64()?
      end
    end

primitive _RemoteFormat
  """
  Writes a value as a Pony literal.
  """
  fun apply(value: RemoteValue): String =>
    match value
    | let s: String => quote(s)
    | let n: I64 => n.string()
    | let f: F64 =>
      let s: String = f.string()
      if s.contains(".") or s.contains("e") or s.contains("n") then s else s + ".0" end
    | let b: Bool => b.string()
    else
      "None"
    end

  fun quote(s: String): String =>
    let out = String(s.size() + 2)
    out.push('"')
    for c in s.values() do
      if c == '"' then out.append("\\\"")
      elseif c == '\\' then out.append("\\\\")
      elseif c == '\n' then out.append("\\n")
      elseif c == '\r' then out.append("\\r")
      elseif c == '\t' then out.append("\\t")
      else out.push(c)
      end
    end
    out.push('"')
    out.clone()
