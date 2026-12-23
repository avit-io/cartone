---
name: refactoring
description: How to clean code and change its structure without changing what it does, in small steps with a proof at each one - after Martin Fowler. Use it before adding something to code that is not ready for it, when the same thing is written twice, to rename, move, extract or remove, and when someone asks to clean up, tidy or refactor (pulire, riordinare, rifattorizzare, togliere doppioni).
---

# Refactoring

Refactoring changes how code is made and not what it does. If what it does changes, it is
another job: use the skill `law-first`.

## Two hats

One at a time, and never both in a commit.

- **Structure.** No new behaviour, no new law, and no law that has to say something else.
- **Behaviour.** The word, the red law, the code, the green law.

When a change is hard, first put on the first hat and make it easy, then make the easy change. When
you find something else to tidy on the way, write it down and go on with what you were doing.

## In order

1. **Is it needed?** Tidy what you are about to touch, or what the user asked for. Ugly code that
   nobody has to change stays as it is.
2. **Clean.** Take away what nobody uses: dead code, a parameter that is always the same, a
   document that says what is no longer true. Look for who uses it before, in the other
   repositories too.
3. **Have a proof.** Before the first step, everything is green. If no law sees the code you will
   move, freeze what it gives now (its files, its output, for real inputs) and check that freezing
   twice gives the same.
4. **One small step, with its name.** Extract, inline, rename, move, change a signature, replace a
   condition with data. One that you can say in a line and undo with one command.
5. **Prove it, and commit.** The laws are green and what was frozen is identical. If it is not, go
   back to the last commit: do not repair on top.
6. **Again, or stop.** Stop when the change you wanted is easy.

## When the same thing is in many places

- Twice may be chance. At the third, it is one thing that has no home.
- **Compare the copies before joining them.** What is equal goes in the common place. What differs
  is either data, and becomes an argument, or an accident, and the user says which one is right.
- The home is the repository that owns the idea, not the one where you found it.
- Then move who uses it, one at a time, each with its own proof. The copies go away last.

## What is worth a step

| You see                                     | The step                                         |
|---------------------------------------------|--------------------------------------------------|
| you need a comment to say what a piece does | extract it, and the name says it                 |
| a name that no longer says what it is       | rename it, everywhere                            |
| a function that uses the things of another  | move it there                                    |
| the same values always together             | make them one value                              |
| the same choice on a kind, in many places   | a sum with its eliminator, or a table            |
| reading, deciding and writing in one piece  | read, compute, apply: what decides becomes pure  |
| something made for a case that never came   | take it away                                     |
| a macro, or a small language, of one's own  | a function: see the skill `good-parts`           |

## Before saying it is done

Say which steps you made, by name, and what proves that nothing changed. Say what you saw and did
not touch. If something did change, even for the better, say it apart: it was the other hat.
