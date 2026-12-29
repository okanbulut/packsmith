Plan the package that the researcher asked for:

<request>
{{description}}
</request>

These existing functions were found in a knowledge base of CRAN packages:

{{candidates}}

Packages that the researcher named: {{named}}

Rules for the plan:

- If the researcher lists functions, plan every one of them, with the names they
  gave. Otherwise plan the smallest set of functions that does what was asked:
  usually 1 to 4. Do not add extras.
- `existing`: if ONE function listed above already does the whole job as asked,
  give its id. Leave it empty if any part is missing, or if the researcher asked
  for something written from scratch. Still give the plan in both cases.
- `name`: a short new package name, using only letters and digits. It must not be
  an existing package.
{{rules}}
