# DUMBLANG

A programming language for the masses.

Programming is too hard. But it doesn't have to be. Most of the difficulty 
comes from unnecessary programming language features that hide what a
program is actually doing. A program should just be a set of instructions
for the computer to carry out, not a ritual only understood by those 
who can memorize a book of incantations.

Dumblang is for those of us who want to program, but don't want to waste 
our time learning all the esoteric nonsense required by most programming
languages.

## design

The design of dumblang is inspired by the dumbest main stream languages, 
specifically python and go. However, dumblang does not include any of 
unnecessary features like:

- exceptions
- recursion
- anonymous functions
- nested function declarations
- inheritance or subtyping
- static type checking
- concurrency
- reflection / introspection / metaprogramming
- operator overloading
- implicit type conversions
- name shadowing

Some other improvements include:

- no libraries or imports: everything you need is built in
- there's a single type of number with arbitrary precision.
- every program starts execution in the `main` routine
- no visibility modifiers. data is private, methods are public

Additional considerations:

- syntax should be like popular languages

