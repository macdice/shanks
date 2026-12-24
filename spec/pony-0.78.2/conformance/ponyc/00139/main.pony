class B
  var data: U64 = 99
class Holder
  let b: B iso = B
  fun get(): this->B iso =>
    match b
    | let b': this->B iso => b'
    end