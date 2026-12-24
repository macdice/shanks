class Holder[T: Bool val]
  let _v: T
  new create(v: T) => _v = v
  fun box do_match(): String =>
    let r: this->T = _v
    match r
    | true => "t"
    | false => "f"
    end
