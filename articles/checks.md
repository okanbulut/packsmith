# How numbers are checked

An AI model can write code that runs and is still wrong. packsmith
therefore tests each function against something that does not depend on
its author: another package, or data with a known answer.

## What the labels mean

| Label | Meaning |
|----|----|
| matched | Agrees with an independent, existing function |
| recovered | Finds the known answers in simulated or hand-worked data |
| unverified | Runs, but nothing confirms the numbers |
| failed | A check did not pass. The code or the check is wrong, so look at both first |

One label covers the whole function, so the report also says what
confirmed each main result, such as an estimate and its confidence
interval:

    alpha_boot(): matched, but not in every result
      alpha: agrees with psych::alpha()
      confidence interval: confirmed only by the AI's own calculation or simulation

packsmith asks the AI to compare every main result with an existing
function, or to say which one comes closest and why it cannot be used.
You see this in the plan, before you say yes. If a function turns out
not to give a result after all, packsmith offers the AI up to four
others before that result rests on the AI’s own calculation alone. The
AI itself names the main results and says which check covers them, so
look whether one is missing.

Every check that could be written must pass for matched or recovered. If
one could not be written, the label says
`(not all of it could be checked)`. The checks are written from the plan
by a separate AI conversation that never sees the code. If one fails, it
is reworked once without showing what the code returned, because the
check itself can contain a slip. Its author sees only what the existing
functions returned. It may not be made less strict. A check that crashes
before comparing anything may be mended further. packsmith also runs
each check on deliberately wrong numbers: if it still passes, it is
reworked or does not count. At the end, it makes one result after the
other 10% too high or too low, for up to a minute. The label names those
where no check notices, as in
`matched (its checks would miss small mistakes in table$se)`: test these
yourself. If a check with random data fails, packsmith repeats it with
other random data. If it then passes, chance decides it: it is reworked
with clearer data, or does not count for or against the code. For ten
common methods, such as coefficient alpha, Mantel-Haenszel DIF and the
Rasch model, packsmith also brings its own [test cases with known
answers](https://github.com/okanbulut/packsmith/tree/main/data-raw/cases).
A package that gets one of them wrong is failed, and the label says how
many were right, and for which result. Corrections are shown before and
after, and noted beside the label, as in
`matched (a check was corrected)`. The author of the code can never
change a check, and the code may not call the function it is compared
with. A repair that breaks a known answer is undone. (The first design
had no rework. Live tests showed that the checks themselves are
sometimes wrong.)

The labels describe tests on small examples. They do not replace your
judgement about whether the method suits your data.

How often the labels are right:
[Tests](https://www.okanbulut.com/packsmith/articles/tests.html).

## Safety

- A reused function must exist in the knowledge base or in an installed
  package.
- Code that deletes or writes files, runs system commands, uses the
  internet or evaluates text as code is shown to you before it runs,
  including code in help examples. If the code changes after your yes,
  you are asked again.
- Generated code is checked in a separate R process with a time limit
  and without the keys and passwords in your environment or `.Renviron`.
- These steps catch accidents and obvious problems. **They are not a
  security sandbox**: code written to get around them could.
- Deleting a package you kept asks first, unless you set `ask = FALSE`.
- packsmith’s own tests run on Windows, Mac and Linux after every change
  to its code. Complete builds with a real AI have been tried on Linux
  only.
