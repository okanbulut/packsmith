There are test cases with known answers for the methods in an R package. Write the
R code that gets each answer from the package. You see only the plan of the package,
and not its code or the answers. They are compared for you later.

<plan>
{{plan}}
</plan>

The cases:

{{cases}}

Rules:

- `code`: R code that uses the given objects by their names and calls the package's own
  functions, without `library()`. Its last line is a named list with the quantities in
  `returns`, such as `list(difficulty = result$p, delta = result$delta[3])`. Each has as
  many numbers as the case says, in the order of the items, people or data sets.
- Every number must come from what the package returns. Take it apart by the names that
  the plan promises, and bring it into the form that the case asks for: pick or sort
  values, subtract their mean, change the sign or direction, turn a letter into a number.
  Never calculate the quantity itself.
- Choose the arguments so that the package does what the case describes. Each case has
  to finish within seconds: where the package repeats something at random, such as a
  bootstrap or simulated data sets, ask for about 20 repetitions.
- `returns`: the quantities that the package gives, by name. Leave out those that the
  plan does not promise, such as a test statistic that the package does not return.
- `cannot`: only if the package gives none of the quantities, if the condition after
  "Only if" is not met, or if the plan treats such data in another way on purpose. Never
  use it because the numbers might differ, or because you are unsure.
- Use only the package and R's own packages. Call the package's own functions by their
  plain names, without `package::`, and others outside base R as `stats::cor()`. Use `set.seed(1)` first if the package uses random numbers. Do
  not use `try()` or `tryCatch()`.
- Give one entry for every case.
