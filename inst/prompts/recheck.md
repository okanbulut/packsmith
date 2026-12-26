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
element taken from a result, a comparison of two different definitions, or a
tolerance that sampling error alone would exceed.

Return a file only if you find a definite mistake in it. Say what the mistake was
in `mistake`, in one plain sentence, and give the complete corrected code. Correct
only the mistake: keep every other test and expectation exactly as it is. If the
tests are right, return no files.
