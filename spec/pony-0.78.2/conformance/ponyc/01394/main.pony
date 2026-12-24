type Step is (StepA | StepB)

primitive StepA
  fun run(next: Step) ? =>
    next.run(StepB)?

primitive StepB
  fun run(next: Step) ? =>
    error