---
name: law-first
description: How to change code that has laws as tests, written with Sinopia in Emacs Lisp - the word, the red law, the code, the green law. Use it to fix a bug or add a feature in a repository that uses sinopia-law, and when someone asks for a law, a property test or a counterexample (una legge, un controesempio, legge rossa, legge verde).
---

# Law first

A change goes in this order. Do not write the code before step 3. If nothing has to behave in a new
way, it is a refactoring: use the skill `refactoring`. If the code is not ready for the change, that
comes first, apart.

1. **The word.** If the change needs a new concept, name it where the project keeps its words, and
   use that word everywhere. If it needs none, go on.
2. **The red law.** Say in one sentence what must always hold, and write it as a law. Run it: it
   must fail, with a counterexample that is the bug. If it is green, it does not see the bug yet:
   change the law or its generator, not the code.
3. **The code.** The least that makes the law green. The laws that were there stay green; if one
   has to say something else, tell the user why.
4. **The green law, tried.** Break the code on purpose, once for each thing the law says, and see
   that it turns red. Then put the code back. A law that nothing turns red says nothing.

## Writing a law

```elisp
(sinopia-law-ert
 (sinopia-law 'reverse-twice
              "Reversing twice gives the list back."
              (list (sinopia-gen-list (sinopia-gen-any)))      ; a generator for each argument
              (lambda (list) (equal (reverse (reverse list)) list))))
```

- `sinopia-law-ert` makes it a test of ERT with the name of the law. `(sinopia-law-check LAW)`
  gives nil, or a list with the arguments that break it.
- Generators: `sinopia-gen-nat`, `-integer`, `-string`, `-symbol`, `-any`, `-element`, `-list`,
  `-tuple`, `-one-of`, `-map`, `-bind`. The cases are the same at every run.
- A property that signals an error does not hold.
- The name says the thing: `list-order-is-its-own`, not `test-order-2`.
- **Look at what is generated.** A law is only as good as its cases: check that the ones that
  matter come (empty, twice the same, renamed, gone), and generate them on purpose if they do not.
  `(sinopia-law-tally LAW CLASSIFY)` counts them: CLASSIFY takes the arguments of a case and gives
  the list of its classes, and a class that never comes is not in the answer. When the cases are
  values of a sum, make a test that each constructor comes.
- For a sum (`sinopia-defdata`) or a codec the laws are there already: `sinopia-card-laws`,
  `sinopia-codec-laws`.
- Some things have no law, only an example: then write the example, and say that it is one.

## Where the code goes

Read, compute, apply. What decides is a pure function on values, and the laws are about it. The
world is touched in one place, at the edge: a buffer with `sinopia-edit-apply`, a script with
`sinopia-effect-perform`. If a law needs a disk, a process or a window, first move what it says
into a function that needs none.

How it is written is in the skill `good-parts`: functions and values, and no macros. A law, or a
specification that gives many of them, is a function that gives values of `sinopia-law`: it needs no
syntax of its own.

## Before saying it is done

Run all the tests, and the compilation without warnings: `make test`, `make compile`, or
`nix flake check`. Say which laws are new, which changed and why, and what no law sees.
