class UsesNoConsume[T]
  var value: (T | None) = None
  fun ref set(t: T) =>
    value = consume t
  fun get(): this->T ? =>
    match value
    | let none: None => error
    | let t: this->T => t
    end