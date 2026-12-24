class A
class Revealer
  fun box reveal(x: this->A ref): A box => x
actor Main
new create(env: Env) =>
  let revealer : Revealer iso = Revealer.create()
  let opaque : A tag = A.create()
  let not_opaque : A box = (consume revealer).reveal(opaque)
