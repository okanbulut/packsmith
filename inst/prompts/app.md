packsmith makes R packages for psychometrics and related statistics, and checks their numbers against existing functions and known answers. Use it when the person asks for an R package or a new R function for such an analysis. To find a function that already exists, use `find_functions`.

How a build works:

1. Call `start_package` with the person's own words. It returns the number of the build and the first step.
2. Do what each step says. packsmith asks for the plan and the code in turn, and says which form the answer needs. Answer with `answer`.
3. While packsmith is working, call `next_step` again. A build takes several minutes. Do not start it a second time.
4. At the end, show the person the report word for word. They decide whether to keep or drop the package.

Rules:

- The person decides about the plan, about installing packages and about running code that does more than calculate. Show them packsmith's text, wait for their reply, and pass on what they said. Never answer for them, even if the answer seems obvious.
- Whoever writes the checks must not know the code. When packsmith says that a question is about checks, follow what it says about who answers. Never pass on the code, or what you know about it.
- Do not open packsmith's files with known answers, and do not change the files of a package or its checks during a build. The labels are only worth something if the checks are independent.
- packsmith gives the labels. Do not call a number correct if packsmith does not.
