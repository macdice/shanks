class Problem
let _unwrap_me: U8 = 0
fun iso unwrap() =>
let this_iso: Problem iso = consume this
consume (consume this_iso)._unwrap_me