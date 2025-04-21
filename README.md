# Tags

NEW TAGS

|                  STACK METADATA TAGS                         |
| ------------------------------------------------------------ |
| Bit Pattern       | Hex tag | Mask   | Value type            |
| ----------------- | ------- | ------ | --------------------- |
| 0xWWWWWWW[www0]   | 0x0     | 0x1    | Number                |
| 0xFFFFFFF[1111]   | 0xF     | 0xF    | True                  |
| 0x7FFFFFF[1111]   | 0xF     | 0xF    | False                 |
| 0xWWWWWWW[w011]   | 0x3     | 0x7    | Forwarding pointer    |
| 0xWWWWWWW[0111]   | 0x7     | 0xF    | Character             |
| 0xWWWWWWW[w101]   | 0x5     | 0x7    | Heap value            |
| 0x0000000[0001]   | 0x1     | 0xF    | Nil                   |

TODO: maybe ask on piazza about heap value being nil

0th index is metadata type
tuples 1st index issize


|                      HEAP METADATA TAGS                      |
| ------------------------------------------------------------ |
| Bit Pattern       | Hex tag | Mask   | Value type            |
| ----------------- | ------- | ------ | --------------------- |
| 0x0000000[0010]   | 0x2     | 0xF    | Tuple                 |
| 0x0000000[0100]   | 0x4     | 0xF    | String                |
| 0x0000000[0110]   | 0x6     | 0xF    | Dictionary            |
| 0xWWWWWWW[1100]   | 0xC     | 0xF    | Closure               |
| 0xWWWWWWW[1110]   | 0xE     | 0xF    | AppendBlock           | 

# Syntax

String concatenation
```
"hello" @ "world"

let x = "4", y = "2" in
    x @ y
```

Converting integers to a string (runtime function)
```
tostring(5)     
;; --> 5
```

String interpolation
```
let x = 4, y = true, z = "meow" in
    "hello <x> in <y> seconds <z>"
;; --> "hello 4 in true seconds meow"
```

Use backslash to escape <id>
```
let x = 4, y = true, z = "meow" in
    "hello \<x> in \<y> seconds \<z>"
;; --> "hello <x> in <y> seconds <z>"
```

Use backslash to escape backslash
```
let x = 4, y = true, z = "meow" in
    "hello \\<x> in \\<y> seconds \\<z>"
;; --> "hello \4 in \true seconds \meow"
```

Creating an empty dictionary
```
let mydict = {}[100] in
    ...
```

Creating a dictionary with items
```
let mydict = {"key1": 4, "key2": 5} in
    ...
```

Adding a key to a dictionary
```
mdict["key1"] := 9
```

Removing a key from a dictionary (runtime provided function)
```
remove(mydict, "key1")
```

# New Runtime Errors

- creating a dictionary entry with a non-string key
- calling remove on a dictionary without the given key
- trying to do string interpolation when the id in the <x> is not defined/in-scope
- accessing the key in a dictionary which doesn't exist
- calling tostring on something that isn't an int

| Error Code | Error Name           | Message                                           | Example           |
| ---------- | -------------------- | ------------------------------------------------- | ----------------- |
| 18         | err_str_not_char     |                                                   |                   |
| 19         | err_key_not_str      | dictionary keys must be strings, got key <item>   |                   |
| 20         | err_key_missing      | key missing in dictionary, got key <string>       |                   |
| 21         | err_str_to_int       | cannot create an integer of string <string>       |                   |
| 22         | err_find_not_dict    | cannot use keys to access non-dictionary <item>   | true["key"]       |
| 23         | err_not_heap_item    | expected element was not a dict, tuple, or str    |                   |
| 24         | err_sub_format_str   | cannot have format strings inside format strings  |                   |
| 25         | err_dict_get_not_str | index when getting item from a dict must be a str | {"hello": 1}[0]   |
| 26         | err_to_int           | toInt expected numeric string                     | toInt("hi")       |
| 27         | err_concat_not_str   | cannot concatenate non-string                     | "hi" @ 2          |
| 28         | err_not_dict         | expected a dictionary                             | keys(4)           |
| 29         | err_key_exists       | dictionary contains two of the same key           | {~i~: 3, ~i~: 4}  |

# Nice to have things
tostring(tuple)
tostring(bool)
use double quotes and single quotes interchangeably (as long as they match)

# String invariants

- All characters are stored as SNAKEVAL chars on the heap
- All contents of a string are characters (meaning that format strings are just a construction form)


# Implementation

| operation             | operands              | type      |
| --------------------- | --------------------- | --------- |
| length                | dict/string/tuple     | prim1     |
| isheapitem (INTERNAL) | any                   | prim1     |
| isdict                | any                   | prim1     |
| isnil                 | any                   | prim1     |
| isstring              | any                   | prim1     |
| ischar                | any                   | prim1     |
| keys                  | dict                  | native    |
| toString              | any                   | native    |
| toInt                 | numeric string        | native    |
| string concat (@)     | string * string       | prim2     |

| concat                | 2 str, 2 tup          | native    | 
| getItem               | thing, index          | native    |  --> helper for EGetItem
| setItem               | thing, index, new_val | native    |  --> helper for ESetItem

new exprs:
dict
string
char

# Characters

to create a SNAKEVAL character:
- get char code of character
- shift left by 4
- add the char tag

to get the actual character given SNAKEVAL character:
- subtract char tag
- shr by 4
- use ascii mappings to get character from number

# Memory layout

tuples
metadata, size, ....., append_ptr

closures
[heap metadata, arity, code pointer, # free vars, var 1, var 2, padding?]

string
metadata, length (snakeval number of chars), ....

dict
metadata, length, items ..., append pointer (null or append pointer to rest of dictionary)

To append to a dictionarty, instead of creating a whole new dictionary, the last block will be a pointer
to the new items added to the dictionary (creating a linked list in memory)





concat(concat(a, b), c)
concat(a, b, c, d)
a @ b @ c @ d  








OLD TAGS

| Bit Pattern       | Value type            |
| ----------------- | --------------------- |
| 0xWWWWWWW[www0]   | Number                |
| 0xFFFFFFF[1111]   | True                  |
| 0x7FFFFFF[1111]   | False                 |
| 0xWWWWWWW[w001]   | Tuple                 |
| 0xWWWWWWW[w101]   | Closure               |
| 0xWWWWWWW[w011]   | Forwarding pointer    |



# Implementation Notes

To garbage collect register-allocated values, we push them onto the stack (so that our gc
finds them when it walks the stack), then we pop them off the stack when gc is done.

We don't use colored registers when unpacking closures. For example, in
    let y = 3, foo = (lambda x: x + y) in foo(4)
Function arguments (x) are still accessed based on their offset from RBP.
Free variables (y) that are stored in closures are still accessed based on their offset from RBP.

In this design, the only things that use colored registers are let-bound variables.

We also decided to desugar bblanks into bnames so that we can keep track of register allocation 
info if there are assignments within the bblank assignment.

# Known Bugs

Our garbage collector sometimes breaks when trying to collect values that have gone out of scope.
We commented-out garbage collection in the submission, but to see the errors you can:
change line 2038 of compile.ml from 
    `let garbage_collection = [] in`
to 
    `let garbage_collection = reserve (Int64.of_int total_moving) t_tag in`
and change line 1679 of compile.ml from 
    `let garbage_collection = [] in`
to 
    `let garbage_collection = reserve heap_addition lambda_tag in`
and run the `suite_gc` set of tests in test.ml.

# Testing

We tested register allocation manually by comparing the assembly and printstack() outputs
of running tests with naive_stack_allocation and register_allocation.
