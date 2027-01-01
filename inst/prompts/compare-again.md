For some results you used known answers, because the function that was to confirm them
does not give them:

{{results}}

These other existing functions may give them:

{{functions}}

Their help:

{{help}}

Look for each of these results whether one of the functions returns that very quantity,
from data that a test can supply. If so, add a check that compares the two. The
researcher is told which results agree with an existing function, and that says more than
your own calculation. The checks you have written stay as they are.

Rules:

- Compare only with a function that gives the same quantity. Work out from its help, and
  from the values in its example, that it follows the definition in the plan. Something
  similar by another definition confirms nothing, and would make a right package look
  wrong. If no function gives a result, or you are not sure, leave the result out. An
  empty list is a good answer.
- `against`: one of the functions above, as "package::function". Where several give the
  result, prefer one marked "installed".
- `results`: the results that the check confirms, by the names above. One check may
  confirm several.
- `description`: for the researcher, in one or two sentences: what is compared, and with
  which data.
- `code`: testthat code, by the same rules as your other checks. Other functions of the
  same package may prepare the data. Some existing functions are slow: two numbers that
  have to agree do so with 200 people as well as with 2,000.
