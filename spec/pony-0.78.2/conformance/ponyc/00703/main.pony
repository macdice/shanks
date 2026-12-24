interface Notifiable
  be notify(v: U32)

class C
  fun \noalloc\ go(n: Notifiable) =>
    n.notify(1)

actor Main
  new create(env: Env) => None