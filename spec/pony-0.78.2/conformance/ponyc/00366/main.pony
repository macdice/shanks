class C
  fun c_ase(x: (I32 | None)): I32 =>
    match x
      | let x1: I32 => x1
      | _ => 42
    end