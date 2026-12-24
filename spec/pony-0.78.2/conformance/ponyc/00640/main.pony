class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[Ai: (I32 | I8), Au: (U32 | U8)]
    (c1_ai_au: C1[(Ai | Au)],
     c1_ai_au_string: C1[(Ai | Au | String val)])