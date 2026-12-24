actor Actr
type Rec is (USize, Actr tag)
class PQ[T: Any #read]
  let _data: Array[T]
  new create() => _data = Array[T]
  fun ref insert(value: T) => _data.push(value)
actor Main
  new create(env: Env) =>
    let pq = PQ[Rec val]
    pq.insert((1, Actr))