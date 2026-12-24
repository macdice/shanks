class val Cell[C: Any #share]
class val Wrap[C: Any #share]
interface Test
  fun z[A: Any #share, B: Any #share]
    (cell_this_a: Cell[this->A],
     cell_this_wrap_b: Cell[this->Wrap[B] val])