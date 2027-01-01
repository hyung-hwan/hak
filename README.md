# HAK - Command Language

![HAK](hak.png)

## Language Syntax

A HAK program is composed of expressions. `( )` is a call, as in lisp, and that
holds everywhere except in the few declaration positions listed under
[Calls and message sends](#calls-and-message-sends).

## Reserved words

Values:

- `nil`
- `true`
- `false`
- `self`
- `super`

Special form expressions:

- `and`
- `break`
- `catch`
- `class`
- `continue`
- `do`
- `elif`
- `else`
- `fun`
- `if`
- `or`
- `return`
- `revert`
- `set`
- `set-r`
- `throw`
- `try`
- `until`
- `var`
- `while`

### do

```
do;
do 10;
do { | k | set k 20; printf "k=%d\n" k; };
```

### and, or

`and` and `or` evaluate their expressions from left to right and stop as soon
as the answer is known. They are special forms, not functions, so nothing
after the deciding expression runs:

```
and false (printf "never\n")    ## false - printf does not run
or true (printf "never\n")      ## true
```

The answer is the value that decided it, not a fresh boolean:

```
(and 1 2 3)          ## 3
(or false false 7)   ## 7
```

Only `false` counts as false. `nil` and every other value count as true:

```
(and nil 1)          ## 1
(or nil 1)           ## nil
```

With one expression, the answer is that expression: `(or 5)` is `5`.
`(and)` and `(or)` with no expression are syntax errors.

A special form cannot be passed around as a value. `core._and` and `core._or`
are the function counterparts, which evaluate every argument - see
[Builtin functions](#builtin-functions). For booleans, the messages `&` and
`|` evaluate both sides too: `(a & b)`, `(a | b)`.

## Literals

- integer `123`, `-45`
- radixed integer `16r1F`, `2r1011`
- floating point `1.25`
- character `'c'`, `#\a`
- named character `#\space`, `#\tab`, `#\newline`, `#\linefeed`, `#\return`,
  `#\backspace`, `#\page`, `#\rubout`, `#\vtab`, `#\nul`
- byte character `b'c'`
- string `"string"`
- byte string `b"string"`
- symbol `#"symbol"`, `#symbol`
- small pointer `0p1234`
- error `0e1`

## Basic Expressions

- function call `(f arg1 ...)` or `f(arg1, ...)`
- message send `(rcv:msg arg1 ...)` or `rcv:msg(arg1, ...)`
- dictionary `#{ "a": 1, "b": 2 }` - the pairs are comma-separated
- array `#[ ]`
- byte array `#b[ ]`
- character array `#c[ ]` - the elements are characters, as in `#c['a', 'b']`
- list `#l[ ]`, a collection - `#l[1, 2, 3]`. `#l[]` is an empty List
- cell chain `#( )` - `#(1, 2, 3)`, or `#(1, 2 . 3)` with the tail 3. It is not
  a collection, and `#()` is nil. See [Lists and cell chains](#lists-and-cell-chains)
- attribute list `[ ]`, as in `class[#b]` and `fun[#ci]`
- destructuring assignment `[a b c] := (f 5)`, which takes the return variables
  of a call - see [Variadic arguments](#variadic-arguments)
- variable declaration `| |` at the start of a block, or `var a b c`. With
  commas, `var a, b, c` can continue on the next line after any comma
- assignment `varname := value` or `set varname value`
- return variables `::` in a parameter list, collected with `set-r`

The elements of `#[ ]`, `#b[ ]`, `#c[ ]`, `#l[ ]` and `#( )` are separated by commas
and compiled, so an expression may stand in any of them:

```
printf "%O\n" #[(+ 1 2), 4]       ## #[3, 4]
```

### Where a comma is required

A comma is required in a list of expressions and optional in a list of names.

- Expressions: the arguments of a glued call `f(a, b)`, the elements of `#[ ]`,
  `#b[ ]`, `#c[ ]`, `#l[ ]` and `#( )`, and the pairs of `#{ }`. An element may
  be an expression, so the comma is the only thing that shows where one ends.
  `#[1 2]` is an error.
- Names: the destructuring tuple `[a b] :=`, the attribute list `class[#a #b]`,
  the variable lists `| a b |` and `var a b`, and the parameter and variable
  lists of `fun f(a b)` and `class X(a b)`. A name can't be read two ways, so
  the comma is optional. `[a b]` and `[a, b]` are the same. One list keeps one
  style, though: `[a, b c]` is an error.

A dictionary pairs a key with its value by a colon and separates the pairs by
commas, `#{ "a": 1, "b": 2 }`. Any of these lists may end with a comma. A
`var` line is the exception: a comma at its end continues the list on the next
line. The whitespace call `(f a b)` takes no comma at all.

## Calls and message sends

`( )` is a call everywhere but the declaration positions - the parameter list
of `fun x(a b)`, the attribute list of `class[#b]` and `fun[#ci]`, and the
instance/class variable list of a class header. Nothing else is taken
literally.

A `(` written against what precedes it, with no space between, is a call of it,
which is what gives the conventional shape:

```
printf("%d\n", 10)       ## the same as (printf "%d\n" 10)
f()                      ## the same as (f)
```

At statement level the outermost parentheses may be dropped:

```
printf "%d\n" 10
```

That is the only place a call goes without parentheses: a whole statement, at
the top level or in a `{ }` block. Everywhere else a position holds one item -
the right side of `:=`, an element of `#[ ]`, `#b[ ]`, `#c[ ]` or `#l[ ]`, an argument
of a glued call and a key or value of `#{ }`. A call there is parenthesized or
glued, as a shell marks a command whose output it assigns with `$( )`:

```
x := (f 1 2)             ## or f(1, 2)
x := f 1 2               ## error - call after ':=' must be parenthesized
#[(f 1), 2]              ## two elements, the first one a call
#[f 1, 2]                ## error - no comma before '1' in array
g((f 1), 2)              ## g gets what f answered, and 2
#[1 2]                   ## error - no comma before '2' in array
```

A form that a keyword leads is not a call, so it needs no parentheses:

```
x := if (> a b) a else b
map(fun(v) { return (* v 2) }, #[1, 2, 3])
```

### Sending a message

`rcv:msg` binds a message to a receiver and is read as a *single item*. It is
sent once its arguments arrive, which happens in one of two ways - a glued `(`
carries them, or the list it heads does:

```
b:twice()                ## no arguments
b:plus(7)                ## one argument
(b:plus 7)               ## the same, with the enclosing list as the argument list
(b:twice)                ## no arguments again
```

Because the binding is one item, a send needs no parentheses of its own and
goes wherever a value goes:

```
r := b:twice()                   ## on the right of an assignment
printf "%d\n" (+ b:plus(1) 2)    ## in an argument
b:itself():tag()                 ## as the receiver of the next send
```

A receiver may be computed, and so may the selector. `rcv:(expr)` evaluates the
parenthesised part and sends whatever symbol it answers:

```
fun pick() { return #twice }
(b:(pick))               ## sends twice
b:(pick)()               ## the same
b:(pick())               ## calls pick, then calls its ANSWER as well - not the form you want
```

The parentheses in `(b:(pick))` are the send's own argument list, exactly as in
`(b:twice)`. Without them the binding heads nothing when it sits in an argument
position, and is refused.

The following forms are refused:

```
a:b:c                    ## a message that was never sent cannot receive another.
                         ## write (a:b):c, or a:b():c
r := a:b                 ## a binding that heads nothing is never sent.
                         ## write (a:b) or a:b()
```

Parentheses around a send that already carries its own glued argument list are
an extra call, for the same reason `(f(1))` calls what `f(1)` answers:

```
K:make(4)(9)             ## send, then call what it answered
(K:make 4)(9)            ## the same
(K:make(4))(9)           ## NOT the same - calls the answer with no arguments
```

### Binary operators

A binary operator between two operands is a message send, so it works for a
receiver whose class defines that selector:

```
class Money: Object(_amt) {
    fun[#ci] new(a) { self._amt := a; return self }
    fun +(other) { return Money:new(core.+(self._amt, other:amt())) }
    fun amt() { return self._amt }
}

a := Money:new(10)
b := Money:new(5)
printf("%O %O\n", (a + b):amt(), a:#+(b):amt())      ## 15, 15
```

### Equality, identity and order

| operator | asks | same as | with a non-number |
|---|---|---|---|
| `=` | equal? | `eql?` | compares by contents |
| `~=` | not equal? | `nql?` | the opposite of `=` |
| `!=` | not equal? | `~=` | another name for `~=` |
| `==` | the same object? | `eqv?` | identity, for every kind of value |
| `~~` | not the same object? | `nqv?` | the opposite of `==` |
| `<` `<=` `>` `>=` | in order? | | error - `parameter not numeric` |

Numbers compare by value, so `1`, `1.0` and `1.00` are all `=`. Anything else
compares by contents: the class, the size and each element, so two strings
with the same characters are `=`. A number is never `=` to a non-number.

```
(= 1 1.0)                   ## true
(= 1.5 1.50)                ## true
(= "abc" "abc")             ## true
(= #[1, 2.0] #[1, 2.00])    ## true - numbers inside compare by value too
(= 1 "1")                   ## false
(!= 1 2)                    ## true
```

`==` asks whether both sides are one object. A small integer, a character,
`nil`, `true`, `false` and a symbol are one object per value. A big integer, a
decimal and a string are objects of their own, so two equal ones made apart
are `=` but not `==`:

```
s := "abc"
(== s s)                        ## true
(== s (sprintf "%s" "abc"))     ## false
(~~ 1 1.0)                      ## true - equal, but not the same object
```

The names follow Smalltalk: a leading `~` negates the operator it is put on,
so `~=` negates `=` and `~~` negates `==`. `!=` is there for readers who
expect it to mean "not equal".

`<`, `<=`, `>` and `>=` order numbers only. Anything else is an error that
names the operand, as in `(< 1 nil)` giving `parameter not numeric - nil`.

Strings are compared with messages. `=` and the orderings count case, and the
order is by character code, so `"B"` comes before `"a"`. `compare` answers
`-1`, `0` or `1` in one call, and `sameAs?` is equality with case ignored:

```
("abc" < "abd")             ## true
("abc":compare "abd")       ## -1
("ab":compare "abc")        ## -1 - a prefix comes first
("Hello":sameAs? "hELLO")   ## true
("Hello" = "hELLO")         ## false
```

Each operator has a function form and a message form, and they are not the
same thing:

| | function form | message form |
|---|---|---|
| written | `(= a b)` | `(a = b)` |
| runs | the built-in comparison | the method `=` of `a`'s class |
| redefined `=` | never called | called |

The function form is fixed and does not look at the class of its operands.
The message form is the one a class can redefine, and the classes in `src/`
do: `Number` compares by value, `String`, `ByteArray` and `Array` compare
their elements, and `Character` and `String` define `<`. A class of your own
inherits `=` from `Object`, which asks `==`, as in Smalltalk:

```
class P: Object { var x; fun[#ci] make(a) { x := a } }
p := (P:make 1)
q := (P:make 1)
(= p q)     ## true  - the same class with equal slots
(p = q)     ## false - Object>>= is identity
```

Send the message wherever a class's own `=` must count. The collections in
`src/collection.hak` do, so a `Set` or a `Dictionary` honors it. A class that
redefines `=` must redefine `hash` to agree.

For booleans, `&` and `|` are messages of `True` and `False`. Like every
message, they evaluate both sides first. `and` and `or` are the special forms
that stop early - see [and, or](#and-or).

```
(true & false)    ## false
(false | true)    ## true
```

## Builtin functions

Arithmetic and comparison:

```
+  -  *  /  div  rem  mdiv  mod  sqrt  abs
<  <=  >  >=  =  ==  !=
bit-and  bit-or  bit-xor  bit-not  bit-shift  bit-left-shift  bit-right-shift
```

`/` between two integers is integer division. An integer carries no scale, the
result takes the wider of the two scales, and the wider of none and none is
none - so the fraction has nowhere to go and is truncated toward zero:

```
(/ 1 3)      ## 0           (/ 7 2)      ## 3
(/ 1 3.0)    ## 0.3         (/ -7 2)     ## -3, toward zero rather than down
(/ 1.00 3)   ## 0.33
```

Give either side a scale and the fraction is kept. Where the intent is integer
division, `div` says so and cannot be misread: `div` and `rem` are the
truncating quotient and remainder, `mdiv` and `mod` their floored
counterparts, so `(div -7 2)` is `-3` while `(mdiv -7 2)` is `-4`.

For a fixed-point decimal, `*` and `/` give the result the wider of the two
operand scales. `core.~*` and `core.~/` give it the scale of the first operand
instead, truncating the rest away toward zero:

```
(* 1.00 12.123)        ## 12.123     (/ 10 4.00)        ## 2.50
(core.~* 1.00 12.123)  ## 12.12      (core.~/ 10 4.00)  ## 2
```

A quotient is the one case where the scale is a choice rather than a
consequence: `1/3` does not terminate, so unlike a sum or a product there is
no scale that falls out of the operands.

Logic and equality:

```
not  core._and  core._or
eqv?  eql?  nqv?  nql?  core.eqk?  core.nqk?
```

How these predicates line up with `=`, `==` and the other operators is in
[Equality, identity and order](#equality-identity-and-order).

`not` negates a boolean and refuses anything else. `core._and` and `core._or`
are the function counterparts of the `and` and `or` special forms (see
[and, or](#and-or)), and they differ from them in every way but the name:

- they evaluate every argument before deciding
- they take two arguments or more
- they accept booleans only
- they answer `true` or `false`, not the deciding value

```
(core._and true false)    ## false
(core._or false true)     ## true
(core._and 1 true)        ## error - boolean parameter expected - 1
```

The underscore is there because `and` and `or` are reserved words.
`(and ...)` always means the special form, and a reserved word cannot be a
segment of a dotted name, so `core.and` is a syntax error.

Type predicates - `nil?` has a plain name, and the rest are reached through
`core.`:

```
nil?
core.boolean?  core.character?  core.error?  core.smptr?  core.integer?
core.numeric?  core.string?  core.array?  core.bytearray?  core.dictionary?
core.fun?  core.class?  core.object?
```

Input, output and the rest:

```
printf  sprintf  scanf  sscanf
getb  getc  gets  putb  putc  puts
va-context  va-count  va-get
```

`sscanf` parses a string against a format and answers an `Array` of the values
it read; `scanf` is the same scanner over one line from the input handler. The
array holds only what matched, so its size reports how far the scan got:

```
printf "%O\n" (sscanf "%d %d" "12 34")    ## #[12 34]
printf "%O\n" (sscanf "%d %d" "12 xy")    ## #[12]
```

The conversions are `%d` for an integer (a bigint if it does not fit), `%x`,
`%o` and `%b` for other radices, `%f` for a fixed-point decimal, `%s` for a run
of non-whitespace, `%c` for exactly one character and `%%` for a literal
percent. A width limits how much is read (`%3d`) and `*` suppresses a
conversion (`%*d`), which consumes input without contributing a value.
Whitespace in the format matches any run of it, including none.

The `get`/`put` pairs read and write the input and output handlers:
`getc`/`putc` one character, `getb`/`putb` one byte, and `gets`/`puts` a
string - a line when reading. Reading answers `nil` at end of input.

The writing side takes any number of arguments and answers how many characters
or bytes went out:

	(putc 'a' 'b' 'c')           ## 3
	(puts "ab" 'c' 12)           ## 5 - writes abc12

It answers `nil` only when the stream ended before anything went out at all. A
stream that ends part way answers the short count rather than `nil`, because
that count is what says where to resume - a write, unlike a read, cannot be
retried from the start without repeating whatever already landed. Writing stops
at the first argument the stream refuses.

`puts` appends nothing, writes a byte array as bytes rather than characters, and
accepts a character or a small integer as well as a string - an integer in its
decimal spelling, so `(puts 12)` writes `12` and answers 2.

Writing to the log channel rather than to the output handler is `core.log` and
`core.logf`. These have no plain names - `log` is left free for a program to
use as it likes.

Further functions live in modules and are reached through a prefix: `core.` for
the object primitives (`core.object-new`, `core.object-class`, `core.+`,
`core.gc`, the process and semaphore primitives), `dic.` for dictionaries
(`dic.get`, `dic.put`, `dic.size`, `dic.has?`) and `sys.` for the operating
system.

Every function with a plain name is reachable through `core.` too, so
`(core.not x)` is `(not x)` and `(core.printf ...)` is `(printf ...)`.

## Class library

The classes written in HAK itself live in `src/` and are pulled in with
`$include-once`:

```
$include-once "object.hak"
```

- `object.hak` - `Object` and the root of the hierarchy
- `collection.hak` - `String`, `Array`, `ByteArray`, `List`, `Dictionary`
- `magnitude.hak` - `Magnitude`, `Character`, `Number`
- `stream.hak` - `Stream`, `HandleStream`, `ByteArrayStream`, `FileStream`
- `text-stream.hak` - `TextStream`, a text layer over any byte stream
- `process.hak` - `Process`, the green process
- `semaphore.hak`, `mutex.hak` - `Semaphore`, `Mutex`
- `external-process.hak` - `ExternalProcess`, `ExternalProcessGroup`
- `kernel.hak` - everything above in one include

### Lists and cell chains

`#l[ ]` and `#( )` both hold a chain of `Cons` cells, but only `#l[ ]` is a
collection.

- `#l[1, 2, 3]` is a `List`. It keeps the first cell, the last cell and the
  size, so `size`, `first`, `last`, `addFirst`, `addLast` and `removeFirst`
  take constant time. `at`, `atPut` and `removeLast` walk the chain. `#l[]` is
  an empty `List` that answers `isEmpty?` and prints as `#l[]`.
- `#(1, 2, 3)` is the chain itself, as in Lisp. A chain is just its first
  cell, so it answers no collection messages, `#()` is nil, and only a chain
  may end in a dotted tail - `#(1, 2 . 3)`.

```
l := #l[1, 2, 3]
l:addLast 4                    ## #l[1, 2, 3, 4]
printf "%O\n" (l:size)         ## 4
printf "%O\n" (l:collect (fun(x) { return (* x 10) }))   ## #l[10, 20, 30, 40]

printf "%O\n" (List:on #(1, 2))   ## #l[1, 2] - copies the cells
printf "%O\n" (#(1, 2):toList)    ## #l[1, 2]
printf "%O\n" (l:cells)           ## #(1, 2, 3, 4) - a new chain
printf "%J\n" #l[1, 2]            ## [1,2]
```

A literal makes a new `List` each time it is evaluated. A dot is refused in
`#l[ ]`: `#l[1 . 2]` is a syntax error. `#l`, `#list` and `a:#l(1)` are still
a symbol and a send. Only a `[` right after `#l` makes the literal.

### Spreading in a literal

`...x` in a literal stands for the elements of `x`. It works in `#( )`, `#l[ ]`,
`#[ ]`, `#b[ ]`, `#c[ ]` and `#{ }`, anywhere in the literal and any number of
times:

```
a := #(1, 2)
b := #[3, 4]
printf "%O\n" #(0, ...a, 9, ...b)     ## #(0, 1, 2, 9, 3, 4)
printf "%O\n" #l[...a, ...b]          ## #l[1, 2, 3, 4]
printf "%O\n" #[...a, ...#l[5]]       ## #[1, 2, 5]
printf "%O\n" #b[...#b[1, 2], 3]      ## #b[1, 2, 3]
printf "%O\n" #(...a . 7)             ## #(1, 2 . 7)

d := #{ 1: "one", 2: "two" }
printf "%O\n" #{ ...d, 2: "TWO" }     ## #{1: "one", 2: "TWO"}
```

- `x` may be an `Array`, a `List`, a cell chain, nil, a `ByteArray`, a `String`
  or a `CharacterArray`. In `#{ }` it must be a dictionary. Anything else
  raises an exception.
- The elements are copied. `#(...a)` is a new chain, and `#{ ...d }` a new
  dictionary.
- In `#{ }`, a later key replaces an earlier one, whether it came from a spread
  or a pair.
- An empty spread adds nothing. `#(...#())` is nil and `#(...#() . 5)` is 5, as
  with Lisp's `append`.
- A bare `...` spreads the extra arguments of the function it is in - see
  [Relaying the extra arguments](#relaying-the-extra-arguments).
- A glued call takes one `...x` as its last argument: `f(a, ...xs)`. `x` may
  be anything a sequence literal takes apart. For a spread anywhere else,
  spread a literal: `f(...#(..., a))`. The parenthesized form `(f ... xs)`
  doesn't take it. A call takes at most 65535 arguments, or 255 in some
  builds, spread or not.

## Defining a function

```
fun function-name(arguments) {
	| local variables |
	function body
}
```

```
set function-name (fun(arguments) {
	| local variables |
	function body
})
```

## Class

```
class[attributes] Name: Superclass (ivars (cvars)) {
    fun[attributes] name(arguments) {
        | local variables |
        function body
    }
}
```

An instance variable is reached through `self.`, a class variable by its bare
name:

```
class A (x y (cv1)) {
    fun[#ci] new() { self.x := 1 ; self.y := 2 ; return self }
    fun[#c] setcv() { cv1 := 99 ; return cv1 }
    fun show() { printf "x=%O y=%O\n" self.x self.y }
}
```

`#ci` marks a class method that instantiates, `#c` a plain class method; a
method with no attribute is an instance method.

### Class variable initialization

A class body is not only a list of methods. Statements written in it run once,
when the class is defined, which is where a class variable gets its value - next
to the declaration rather than in a separate method somebody has to remember to
call:

```
class Counter ((count limit)) {
    count := 0
    set limit 100

    fun[#ci] new() { count := (+ count 1) ; return self }
    fun[#c] howMany() { return count }
    fun[#c] getLimit() { return limit }
}

a := (Counter:new)
b := (Counter:new)
printf "%O of %O\n" (Counter:howMany) (Counter:getLimit)    ## 2 of 100
```

The initializer is an ordinary expression, so it may compute and may use
classes defined before this one:

```
class P ((base)) {
    base := 100
    fun[#c] getBase() { return base }
}

class Q ((derived)) {
    derived := (+ (P:getBase) 1)
    fun[#c] get() { return derived }
}

printf "%O\n" (Q:get)    ## 101
```

Three things the body cannot do, all following from when it runs:

- It cannot touch an instance variable. The body runs once and there is no
  instance yet, so `x := 5` against an ivar is refused with *prohibited access
  to instance variable*. Instance variables are set in a `#ci` method.
- It cannot send to the class being defined. The name is not bound until the
  definition completes, so calling one of its own class methods from the body
  reaches `nil`.
- A class variable and a method may not share a name - the second is reported
  as a *duplicate method name*.

```
class[#b] B (a b) {
    fun[#ci] new() {
        self.a := 88
        self.b := 99
    }

    fun print() {
        printf "A: %d B: %d\n" self.a self.b
    }
}

class[#b] C: B (c) {
    fun[#ci] new() {
        super:new
        self.c := 77
    }

    fun print() {
        super:print
        printf "C: %d\n" self.c
    }
}

x := (C:new)
x:print
```


## Redefining a primitive function

```
fun + (a b) {
	core.+ a b 9999
}
printf "%d\n" (+ 10 20)
```

## Variadic arguments

```
fun fn-y (t1 t2 va-ctx) {
        | i |
        set i 0
        while (< i (va-count va-ctx)) {
                printf "fn-y=>Y-VA[%d]=>[%d]\n" i (va-get i va-ctx)
                set i (+ i 1)
        }
}

fun x(a b ... :: x y z) {
    |i|

##  printf "VA_COUNT(x) = %d\n" (va-count)
    set x "xxx"
    set y "yyy"
    set z "zzz"
    set z (+ a b)

    set i 0
    while (< i (va-count)) {
        printf "VA[%d]=>[%d]\n" i (va-get i)
        set i (+ i 1)
    }
    fn-y "hello" "world" (va-context)

    return
}

printf "--------------------------\n"
printf "[%O]\n" (x 10 20 30)
printf "--------------------------\n"
set q (set-r a b c (x 10 20 30 40 50))
printf "--------------------------\n"
```

The `...` takes the extra arguments and `::` names the return variables. At the
call site those are collected either with `set-r` or by destructuring:

```
set-r p q (f 10)          ## p and q take the first two return variables
t := ([a b c] := (f 10))  ## the same, and t takes the first one
```

### Relaying the extra arguments

Writing `...` as the **last argument of a call** passes on everything this
function itself received beyond its fixed parameters:

```
fun three(a b c) { printf "%O %O %O\n" a b c }

fun relay(x ...) {
    three(x, ...)         ## three gets x, then everything relay got past x
}

relay 1 2 3               ## 1 2 3
```

The two uses of `...` are inverses and never share a position - one is a
parameter list, the other an argument list - so there is no ambiguity between
collecting and relaying.

A relayed argument is an ordinary argument, so the callee needs to know nothing
about how it was called. If the callee is itself variadic, what it receives
becomes *its* pack, and `va-count` inside it sees the full number - which is
what lets relays chain:

```
fun counter(...) { return (va-count) }
fun once(...) { return counter(...) }
fun twice(...) { return once(...) }

printf "%O\n" (twice 1 2 3 4 5)    ## 5
```

It works the same in a message send, including one to `super`, and alongside
return variables. An empty pack relays nothing, so relaying into a fixed-arity
function is fine when there is nothing extra to pass and raises the ordinary
arity error when there is.

Two forms are refused. `...` anywhere but last is an error, which keeps the
argument order unambiguous; and `...` inside a function that declared no `...`
parameter is an error rather than a silent relay of nothing.

#### The pack belongs to the function that declared it

`...` reaches the pack of the function **directly** containing it. A nested
function does not inherit the pack of the one around it, even when that outer
function is variadic:

```
fun x(a b ...) {
    return (fun() {
        printf "%d %d %d\n" a b ...    ## refused
    })
}
```

```
syntax error - '...' not usable in a function that has no '...' parameter
```

The inner function declares no `...` of its own, so it has no pack to relay.
This is not a rule of its own - `va-count` and `va-get` already answer for the
function directly containing them, so an inner function sees a count of zero
where the outer one sees three:

```
fun x(a b ...) {
    | g |
    g := (fun() { return (va-count) })
    printf "outer va-count = %d\n" (va-count)    ## 3
    printf "inner va-count = %d\n" g()           ## 0
}

x 1 2 3 4 5
```

Relaying is refused at compile time rather than quietly passing nothing, which
is what the same code would do if it were allowed. Where an inner function does
need the outer arguments, name them or pass them in explicitly.

The older way - passing `(va-context)` explicitly and reading it with
`(va-count ctx)` and `(va-get i ctx)` - still works. It is no longer the only
way, and unlike a relay it requires the callee to be written for it.

## HAK Exchange Protocol

`lib/x-server.c` and `lib/x-client.c` implement a small server and client that
let one process feed HAK source to an interpreter in another and read back what
it prints and what it answers. The server accepts a connection, hands it to a
worker thread and gives that worker an interpreter of its own. `bin/hak-x`
drives both ends:

```
hak-x server bind-address:port
hak-x client [options] address:port script-to-run
```

The wire format is binary. It is declared in `lib/hak-x.h` and parsed by
`lib/x-proto.c`. Earlier revisions spoke a line-oriented `.SCRIPT`/`.OK`
dialogue; that is gone.

### Packet format

Everything on the wire is a packet: a three-byte header and an optional
payload.

```
  byte 0   id          reserved packet identifier
  byte 1   bits 7..4   the high 4 bits of the payload length
           bits 3..0   the packet type
  byte 2               the low 8 bits of the payload length
```

Sending and receiving are the two halves of that packing:

```c
hdr.id   = 1;
hdr.type = type | (((len >> 8) & 0x0F) << 4);
hdr.len  = len & 0xFF;
```

```c
type = hdr.type & 0x0F;
len  = (hak_uint16_t)hdr.len | ((hak_uint16_t)(hdr.type >> 4) << 8);
```

The length is therefore 12 bits, and one packet carries at most 4095 bytes of
payload - `HAK_XPKT_MAX_PLD_LEN`, which is also the size of the receive buffer.
There is no byte-order question, since each half of the length has a named byte
of its own.

`id` is reserved. Both ends write 1 and neither reads it. It is where
concurrent requests on one connection would be told apart.

A sender with more than 4095 bytes to deliver splits them across consecutive
packets of the same type. There is no continuation flag and no reassembly: the
receiver passes each payload to its handler as it arrives, and every type is
defined so that arriving in pieces means the same as arriving whole.

### Packet types

The type field is 4 bits, so sixteen are possible. Eleven are declared in
`enum hak_xpkt_type_t`.

| value | name | direction | payload |
| ----- | ---- | --------- | ------- |
| 0  | `CODE`         | C -> S | HAK source text, fed to the reader as it arrives |
| 1  | `EXECUTE`      | C -> S | empty - run what has been fed so far |
| 2  | `ERROR`        | S -> C | an error message as text |
| 3  | `RETVAL`       | S -> C | the value the script answered, formatted with `[%O]` |
| 4  | `STDIN`        | C -> S | accepted and discarded - not implemented |
| 5  | `STDOUT`       | S -> C | whatever the running script wrote |
| 6  | `STDERR`       | S -> C | declared, never sent |
| 7  | `INFORM`       | both   | declared, never sent |
| 8  | `LIST_WORKERS` | C -> S | accepted and ignored - not implemented |
| 9  | `KILL_WORKER`  | C -> S | accepted and ignored - not implemented |
| 10 | `DISCONNECT`   | both   | empty - the server ends the session on it |

### A session

The client reads its input - the file named on the command line, or standard
input - and sends each read as a `CODE` packet. On end of input it sends
`EXECUTE` with no payload.

The server hands each `CODE` payload to `hak_feedbchars()`, the same
feed-driven reader the REPL uses, so the script is compiled as it arrives
rather than buffered whole. A compile error is answered with an `ERROR` packet
and the feed carries on, so one bad expression does not end the session.

`EXECUTE` has three outcomes:

 * The feed is incomplete - `hak_feedpending()` is true, as after `k := (+ 1`.
   The server answers `ERROR` with `feed more` and waits for the rest.
 * `hak_execute()` fails. The server sends `ERROR` with the message and drops
   the connection.
 * It succeeds. The server sends `RETVAL` with the answer.

Anything the script writes while it runs goes out as `STDOUT` packets as it is
produced, ahead of the `RETVAL` or `ERROR` that ends the run.

As a client, `bin/hak-x` writes `STDOUT` payloads to its own standard output,
and `ERROR` and `RETVAL` to standard error as `ERROR: ...` and
`RETURN VALUE: ...`. It stops when `RETVAL` arrives. It does not stop on
`feed more`, so a truncated script leaves it waiting.

### Example

A whole session running the one-line script

```
printf "hello, world\n"
```

on the wire, captured between the two ends:

```
C->S  01 00 18  70 72 69 6e 74 66 20 22 ...      CODE,    24 bytes
      |  |  |
      |  |  `-- length 0x018 = 24
      |  `----- type 0, and 0 for the high nibble of the length
      `-------- id

C->S  01 01 00                                   EXECUTE,  0 bytes

S->C  01 05 0d  68 65 6c 6c 6f 2c 20 ...         STDOUT,  13 bytes  "hello, world\n"
S->C  01 03 05  5b 6e 69 6c 5d                   RETVAL,   5 bytes  "[nil]"
```

A script that fails at run time ends with `ERROR` and no `RETVAL`:

```
C->S  01 00 0c  6e 6f 73 75 63 68 66 75 6e ...   CODE,    12 bytes  "nosuchfun 1\n"
C->S  01 01 00                                   EXECUTE,  0 bytes
S->C  01 02 49  65 78 63 65 70 74 69 6f 6e ...   ERROR,   73 bytes
                "exception not handled - "nosuchfun accessed without
                 initialization" (-:1)"
```

### Not yet implemented

`STDIN`, `STDERR`, `INFORM`, `LIST_WORKERS` and `KILL_WORKER` are declared and
reach the server's dispatcher, but none of them does anything there yet.
`lib/hak-x.h` carries a note to fold `LIST_WORKERS` and `KILL_WORKER` into one
`CONTROL` type with sub-commands rather than spending a type code on each.
