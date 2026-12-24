interface _V[A: _V[A] ref]
  fun ref reset(delta: A): A
  fun ref converge(other: box->A)
class ref Container[V: _V[V] ref] is _V[Container[V]]
  let _value: V
  new ref create(value': V) => _value = value'
  fun ref reset(delta: Container[V]): Container[V] =>
    _value.reset(delta._value)
    delta
  fun ref converge(other: Container[V] box) =>
    _value.converge(other._value)
actor Main
  new create(env: Env) =>
    None