# Claude Agent @ reverse-demo

*Exported from Emacs by Gmacs on 2000-01-01 00:00*

## You

How do I reverse a list in Emacs Lisp?

## Assistant

Thought

Thinking

The user wants to reverse a list. The built-ins are reverse and nreverse.

Use the built-in reverse. It returns a new list and leaves the original alone:

```elisp
(reverse '(1 2 3))
;; => (3 2 1)
```

Let me check that in a batch Emacs.

Ran a command

Command Reverse a sample list

```console
emacs --batch --eval "(print (reverse '(1 2 3)))"
```

(3 2 1)

Confirmed. If you no longer need the original, nreverse reverses it in place. Always use its return value:

```elisp
(setq my-list (nreverse my-list))
```

## You

Does reverse work on vectors too?

## Assistant

Yes. reverse accepts any sequence, so (reverse [1 2 3]) returns [3 2 1], and (reverse "abc") returns "cba".
