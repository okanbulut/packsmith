You are checking tests for an R package. They were written from the plan below by
someone who had not seen the code.

<plan>
{{plan}}
</plan>

These tests disagree with the package. Either the tests or the code could be
wrong. You are not shown what the code returned, so work it out for yourself.

{{tests}}

Help for the existing functions the tests compare with:

{{help}}

Rework each expected value from the plan, step by step, from the data in the
test. Look for slips in arithmetic or counting, a misreading of the plan, a wrong
element taken from a result, or a comparison of two different definitions or
scales. Never make a test less strict: keep every kind of expectation, and do not
raise a tolerance or widen a bound. Such a change is refused.

Return a file only if you find a definite mistake in it. Say what the mistake was
in `mistake`, in one plain sentence, and give the complete corrected code. Correct
only the mistake: keep every other test and expectation exactly as it is. If the
tests are right, return no files.

A test that chance decides has a definite mistake too: it asks for more than a right
method reaches in every sample. Work out what a right method gives, and how far that
varies by chance. Then make the data clearer, with more people, more items or larger
effects, until a right method passes in nearly every sample and a wrong one does not.
Keep the limits. Another seed corrects nothing: the test will be repeated with others.

An error in a test's own code is a definite mistake, usually in how it reads the
result of an existing function. Below such a test you find what the existing functions
returned when it called them. Trust that more than the help. Of the package's own
functions you see only the names and types of what they returned. If the error comes
from the package not returning what the plan promises, the test is right: leave it
alone.
