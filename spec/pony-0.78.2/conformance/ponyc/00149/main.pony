type AliasedResult[T2] is (T2^ | (T2^, U32))
class Container[T: Any #any]
  fun pick(): AliasedResult[T] ? => error
  fun take() ? =>
    match pick()?
    | let v: T => None
    end
actor Main
  new create(env: Env) => None