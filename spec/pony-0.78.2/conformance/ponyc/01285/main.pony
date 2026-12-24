trait T1
interface Test
  fun f[A, B: T1 #read](a: A, this_a: this->A, b_a: B->A,
    b_b_a: B->B->A, box_a: box->A, val_a: val->A)
