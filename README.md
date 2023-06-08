# miniracket

## Language Description

```
program         := expr
expr            := integer | variable | let | primitive
let             := (let ((variable)) expr expr)
primitive       := (primitive-op arg ...)
primitive-op    := + | - | read
```

## Usage

The compiler takes either a filename to read from or reads from `stdin`. It spits out x86 assembly code, which can be redirected to file.

```console
$ racket main.rkt <filename> > test.S
$ gcc test.S runtime.c -o program
$ ./program
```
