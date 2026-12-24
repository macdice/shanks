type AliasedPair[T] is (T, T)
class Container[T: Any #any]
  fun pick(): AliasedPair[T] ? => error
  fun take() ? =>
    match pick()?
    | (let a: T, let b: T) => None
    end
actor Main
  new create(env: Env) => None