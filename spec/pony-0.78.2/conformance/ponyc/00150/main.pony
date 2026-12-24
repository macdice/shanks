type AnyT[T] is T
class Holder[T: Any #any]
  fun pick(): T ? => error
  fun take() ? =>
    match pick()?
    | let v: AnyT[T] => None
    end
actor Main
  new create(env: Env) => None