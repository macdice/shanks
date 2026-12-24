class HashFunction[H]
class AnyMap[K, V]
  fun values(): Iterator[V] =>
    object ref is Iterator[V]
      fun ref has_next(): Bool =>
        let x: HashFunction[box->A!] = HashFunction[box->A!]
        false
      fun ref next(): V ? => error
    end
actor Main
  new create(env: Env) => None