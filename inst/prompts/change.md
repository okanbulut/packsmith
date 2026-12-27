The package exists already, and this is its plan:

<plan>
{{plan}}
</plan>

The researcher wants this change:

<change>
{{change}}
</change>

These existing functions were found in a knowledge base of CRAN packages:

{{candidates}}

Packages that the researcher named: {{named}}

Plan the change, and give only what is different. Everything you leave out stays
exactly as it is.

- `functions`: the complete entry of every function that is new, or that must work
  differently. People already use this package, so copy whatever the change does not
  touch word for word: names, arguments, returned value and treatment of missing
  responses. A new argument needs a default that keeps the old behaviour, unless the
  change asks for something else. If a function calls one that changes, list it only
  if it has to change too. Do not add extras.
- `remove`: names of functions to delete, only if the researcher wants that.
- `checks`: every check of the functions you listed, including their old ones that
  still hold. Give no checks for other functions. To change only a check, list its
  function too.
- `title`: only if the old title no longer fits.

These rules hold for what you add or change:

{{rules}}
