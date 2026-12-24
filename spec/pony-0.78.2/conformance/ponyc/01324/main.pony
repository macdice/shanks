interface State[S, I, O]
 fun val apply(state: S, input: I): (S, O)
 fun val bind[O2](next: State[S, O, O2]): State[S, I, O2]
