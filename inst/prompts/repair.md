The package was built and checked, and there are problems:

{{problems}}

Find the cause in your code and fix it. If your code reads something from an existing
function that is not there, use the names shown above. Never turn such a mistake into
missing values with a warning. The checks were written from the plan by
someone else, and you cannot change them. Do not special-case the values used in
a check, do not weaken the method to make a check pass, and do not drop the
existing functions the plan reuses: the plan still says what each function must
do. Do the whole job: a function may not stop because a part of it is not written.

Give the complete code of the functions you change, and leave out the rest. If you
are sure that your code already does what the plan says, return no functions. Do
not mention these problems or the checks in the code or its comments.
