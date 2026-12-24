type A1 is (None | Array[iso->A1])
type A2 is (None | Array[trn->A2])
type A3 is (None | Array[ref->A3])
type A4 is (None | Array[val->A4])
type A5 is (None | Array[tag->A5])
type A6 is (None | Array[box->A6])
actor Main
  new create(env: Env) =>
    None