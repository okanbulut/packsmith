An R package is tested with cases whose answers are known. Someone who saw only the
plan of the package wrote the code that gets each answer from it.

<plan>
{{plan}}
</plan>

For these cases the numbers did not agree with the answer, or the code stopped. Either
the package or the code below could be wrong. You are not shown the answers, nor the
numbers that the package returned.

{{cases}}

Look for a definite mistake in the code: a wrong name or element, items or categories
in the wrong order, a direction or scale that the case does not ask for, an argument
that does not fit the case. Trust the form of what the functions returned more than the
plan.

Return a file only if you find such a mistake. Say what it was in `mistake`, in one
plain sentence, and give the complete corrected code: only the lines for this case, which
end with the named list. Every number must still come from the package. Leave a quantity
out of the list only if the plan does not promise it. If the package stopped because it
does not accept something that the case needs, or does not return what the plan promises,
the code is right. Then return no files.
