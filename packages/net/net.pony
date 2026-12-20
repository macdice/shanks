"""
# Net Package (Shanks)

This is Shanks's stand-in for ponyc's `net` package, whose sockets are C
code in the Pony runtime.  It has the same names and shapes for TCP, so
programs written for ponyc's `net` run in Shanks unchanged as long as
they keep to the common parts: listeners (`TCPListener` and
`TCPListenerActor`), server and client connections (`TCPConnection`,
`TCPConnectionActor`, and the two lifecycle event receivers), `send`,
`close`, and the results and reasons these use.  SSL, UDP, timers,
socket options and backpressure are not here.

The sockets themselves are Emacs network processes, reached through
`@shanks_tcp_...` calls that shanks-net.el provides.
"""

use @shanks_tcp_listen[U32](host: String, port: String, listener: TCPListenerActor tag)
use @shanks_tcp_listen_port[U32](fd: U32)
use @shanks_tcp_attach[None](fd: U32, conn: TCPConnectionActor tag)
use @shanks_tcp_connect[U32](host: String, port: String, conn: TCPConnectionActor tag)
use @shanks_tcp_send[Bool](fd: U32, data: (ByteSeq | ByteSeqIter))
use @shanks_tcp_close[None](fd: U32)
use @shanks_tcp_peer[String](fd: U32)

primitive NetAuth
  new create(from: AmbientAuth) => None

primitive TCPAuth
  new create(from: (AmbientAuth | NetAuth)) => None

primitive TCPListenAuth
  new create(from: (AmbientAuth | NetAuth | TCPAuth)) => None

primitive TCPConnectAuth
  new create(from: (AmbientAuth | NetAuth | TCPAuth)) => None

primitive TCPServerAuth
  new create(from: (AmbientAuth | NetAuth | TCPAuth | TCPListenAuth)) => None

primitive KeepReading
primitive YieldReading
type ReadAction is (KeepReading | YieldReading)

primitive SendAccepted
primitive SendErrorNotConnected
primitive SendErrorNotWriteable
type SendError is (SendErrorNotConnected | SendErrorNotWriteable)
type SendResult is (SendAccepted | SendError)

primitive StartFailedSSL
type StartFailureReason is StartFailedSSL

primitive ConnectionFailedDNS
primitive ConnectionFailedTCP
primitive ConnectionFailedSSL
primitive ConnectionFailedTimeout
primitive ConnectionFailedTimerError
type ConnectionFailureReason is
  ( ConnectionFailedDNS | ConnectionFailedTCP | ConnectionFailedSSL
  | ConnectionFailedTimeout | ConnectionFailedTimerError )

class val NetAddress
  """
  Only the text of the address, as host:port.
  """
  let _text: String
  new val create(text: String) => _text = text
  fun string(): String iso^ => _text.clone()

trait tag TCPListenerActor
  fun ref _listener(): TCPListener
  fun ref _on_accept(fd: U32): TCPConnectionActor ?
  fun ref _on_closed() => None
  fun ref _on_listen_failure() => None
  fun ref _on_listening() => None

  be dispose() =>
    _listener().close()

  be _finish_initialization() =>
    _listener()._finish_initialization()

  be _shanks_accepted(fd: U32) =>
    _listener()._shanks_accepted(fd)

class TCPListener
  let _host: String
  let _port: String
  var _fd: U32 = 0
  var _enclosing: (TCPListenerActor ref | None)

  new create(auth: TCPListenAuth, host: String, port: String,
    enclosing: TCPListenerActor ref)
  =>
    _host = host
    _port = port
    _enclosing = enclosing
    enclosing._finish_initialization()

  new none() =>
    _host = ""
    _port = ""
    _enclosing = None

  fun ref _finish_initialization() =>
    match _enclosing
    | let e: TCPListenerActor ref =>
      _fd = @shanks_tcp_listen(_host, _port, e)
      if _fd == 0 then e._on_listen_failure() else e._on_listening() end
    end

  fun ref _shanks_accepted(fd: U32) =>
    match _enclosing
    | let e: TCPListenerActor ref =>
      try e._on_accept(fd)? else @shanks_tcp_close(fd) end
    end

  fun ref close() =>
    if _fd != 0 then
      @shanks_tcp_close(_fd)
      _fd = 0
      match _enclosing
      | let e: TCPListenerActor ref => e._on_closed()
      end
    end

  fun ref local_address(): NetAddress =>
    NetAddress(_host + ":" + @shanks_tcp_listen_port(_fd).string())

trait tag TCPConnectionActor
  fun ref _connection(): TCPConnection

  be dispose() =>
    _connection().close()

  be _finish_initialization() =>
    _connection()._finish_initialization()

  be _shanks_received(data: Array[U8] iso) =>
    _connection()._shanks_received(consume data)

  be _shanks_closed() =>
    _connection()._shanks_closed()

trait ServerLifecycleEventReceiver
  fun ref _connection(): TCPConnection
  fun ref _on_started() => None
  fun ref _on_closed() => None
  fun ref _on_received(data: Array[U8] iso): ReadAction => KeepReading
  fun ref _on_start_failure(reason: StartFailureReason)

trait ClientLifecycleEventReceiver
  fun ref _connection(): TCPConnection
  fun ref _on_connecting(inflight_connections: U32) => None
  fun ref _on_connected() => None
  fun ref _on_connection_failure(reason: ConnectionFailureReason)
  fun ref _on_closed() => None
  fun ref _on_received(data: Array[U8] iso): ReadAction => KeepReading

class TCPConnection
  var _fd: U32 = 0
  var _open: Bool = false
  let _host: String
  let _port: String
  var _enclosing: (TCPConnectionActor ref | None)
  var _receiver: (ServerLifecycleEventReceiver ref | ClientLifecycleEventReceiver ref | None)

  new client(auth: TCPConnectAuth, host: String, port: String, from: String,
    enclosing: TCPConnectionActor ref, ler: ClientLifecycleEventReceiver ref)
  =>
    _host = host
    _port = port
    _enclosing = enclosing
    _receiver = ler
    enclosing._finish_initialization()

  new server(auth: TCPServerAuth, fd': U32,
    enclosing: TCPConnectionActor ref, ler: ServerLifecycleEventReceiver ref)
  =>
    _fd = fd'
    _host = ""
    _port = ""
    _enclosing = enclosing
    _receiver = ler
    enclosing._finish_initialization()

  new none() =>
    _host = ""
    _port = ""
    _enclosing = None
    _receiver = None

  fun ref _finish_initialization() =>
    match (_enclosing, _receiver)
    | (let e: TCPConnectionActor ref, let s: ServerLifecycleEventReceiver ref) =>
      _open = true
      @shanks_tcp_attach(_fd, e)
      s._on_started()
    | (let e: TCPConnectionActor ref, let c: ClientLifecycleEventReceiver ref) =>
      c._on_connecting(1)
      _fd = @shanks_tcp_connect(_host, _port, e)
      if _fd == 0 then
        c._on_connection_failure(ConnectionFailedTCP)
      else
        _open = true
        c._on_connected()
      end
    end

  fun ref send(data: (ByteSeq | ByteSeqIter)): SendResult =>
    if not _open then return SendErrorNotConnected end
    if @shanks_tcp_send(_fd, data) then SendAccepted else SendErrorNotConnected end

  fun ref close() =>
    if _open then
      _open = false
      @shanks_tcp_close(_fd)
      _closed()
    end

  fun ref hard_close() =>
    close()

  fun is_closed(): Bool => not _open

  fun is_writeable(): Bool => _open

  fun ref remote_address(): NetAddress =>
    NetAddress(@shanks_tcp_peer(_fd))

  fun ref _shanks_received(data: Array[U8] iso) =>
    if _open then
      match _receiver
      | let s: ServerLifecycleEventReceiver ref => s._on_received(consume data)
      | let c: ClientLifecycleEventReceiver ref => c._on_received(consume data)
      end
    end

  fun ref _shanks_closed() =>
    if _open then
      _open = false
      _closed()
    end

  fun ref _closed() =>
    match _receiver
    | let s: ServerLifecycleEventReceiver ref => s._on_closed()
    | let c: ClientLifecycleEventReceiver ref => c._on_closed()
    end
