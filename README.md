# Strings and Dictionaries (MAMBA)

by Maya Zeldin and Amanda Greene

This project adds strings and dictionaries to the SNAKE language. 

Strings are denotted by the characters between a "~"s (chosen for its similarity to a snake). For example, `~Hello World!~` represents the string "Hello World!". 

Format strings use `<id>` syntax to interpolate strings into a larger string. For example, the program `let age = ~999~ in ~I am <age> years old~` evaluates to the string "I am 999 years old". Note that the interpolated identifiers must refer to string values, so you might have to call `toString` on them first.

The syntax of dictionaries is `{ key1: value1, key2: value2, ... }`. Dictionary keys must be strings and cannot have repeating keys. Dictionary values can be of any type (including nil). Dictionary values are mutable, but keys are immutable and cannot be removed.

Mappings by
Amanda and
Maya
Behold
All
!

## Syntax

String concatenation
```
~hello~ @ ~ world~;             # ~hello world~

let x = ~4~, y = ~2~ in
    x @ y                       # ~42~
```

Converting integers to a string and vice versa (runtime provided function)
```
let five = toString(5) in       # toString(5) --> ~5~
    toInt(five)                 # toInt(~5~) --> 5
```

Format strings
```
let x = toString(4), y = toString(true), z = ~meow~ in
    ~hello <x> in <y> seconds <z>~;
# --> ~hello 4 in true seconds meow~

let x = 4, y = true, z = ~meow~ in
    ~hello <x> in <y> seconds <z>~
# --> Error: cannot interpolate non-string in format string, got 4
```

Creating dictionaries
```
{};
{"one"};
{"four": 4, "two": 2}
```

Adding a key to a dictionary
```
let mydict = {} in
    mdict[~key1~] := 4;     # note this line evaluates to 4
    mydict
# --> {~key1~: 4}
```

Mutating the value of a key in a dictionary
```
let mydict = {} in
    mydict[~key1~] := true;
    print(mydict);              # {~key1~: true}
    mydict[~key1~] := 5;
    mydict[~key2~] := ~10~;
    mydict                      # {~key1~: 5, ~key2~: ~10~}
```


## New Operations

| operation             | operands              | type      | return value | Possible Errors    | extra notes |
| --------------------- | --------------------- | --------- | ------------ | ------------------ | ----------- |
| length                | dict/string/tuple     | prim1     |  int         |  err_not_heap_item |
| isdict                | any                   | prim1     |  boolean     |                    |
| isnil                 | any                   | prim1     |  boolean     |                    |
| isstring              | any                   | prim1     |  boolean     |                    |
| keys                  | dict                  | native    |  tuple       | err_not_dict       |
| toString              | any                   | native    |  string      | err_out_of_memory  | 
| toInt                 | numeric string        | native    |  toInt       | err_to_int         |
| string concat (@)     | string * string       | prim2     |  string      | err_concat_string,  err_out_of_memory  |
| getItem               | thing, index          | native    |  thing       | many (read below)  | EGetItem helper
| setItem               | thing, index, new_val | native    |  thing       | many (read below)  | ESetItem helper
| ischar (INTERNAL)     | any                   | prim1     |  boolean     |                    |
| isheapitem (INTERNAL) | any                   | prim1     |  boolean     |                    |

Description of New User Operations

Length: 
- Description: 
    - returns the length of the given item. 
    - For a string, this will be the total number of characters
    - For a list, this will be the total number of items
    - For a dictionary, this will be the total number of keys
- Syntax: length(x) where x is a valid heap item (tuple, string or dict)
- Error: 
    - Not Heap Item (will raise an error if the given value is not a tuple, string, or dict) 

IsDict:
- Description: returns true if the given item is a dictionary, false otherwise
- Syntax: isDict(x) where x is a thing

IsNil: 
- Description: returns true if the given item is nil, false otherwise
- Syntax: isNil(x) where x is a thing

IsString: 
- Description: returns true if the given item is string, false otherwise
- Syntax: isString(x) where x is a thing

Keys: 
- Description: 
    - returns a list of all the keys in the dictionary 
- Syntax: keys(x) where x is a valid dictionary
- Error: 
    - Not Dict (will raise an error if the given value is not a dict) 
    - Out of Memory (will raise an error if there is not enough space to make the list)

ToString: 
- Description: 
    - Converts the given thing into its string representation
    - Ex: 
        - toString((1, 2)) -> ~(1, 2)~
        - toString({~hi~: 3}) -> ~{~hi~: 3}~
        - toString(123) -> ~123~
- Syntax: toString(x) where x is a thing 
- Error: 
    - Out of Memory (will raise an error if there is not enough space to make the string)

ToInt
- Description: 
    - Converts a numeric string into an integer 
    - Ex: 
        - toInt(~12~) -> 12
        - toInt(~hi~) -> error
        - toInt((1, 2)) -> error
- Syntax: toInt(x) where x is a numeric string
- Error:
    - Not Numeric String (will raise an error if given a non-numeric string)

String Concatenation: 
- Description
    - Given two strings, creates a new string that is a concatenation of the two strings
- Syntax: str1 @ str2
- Error: 
    - Out of memory (Not enough space to create the new string)
    - Not String (either str1 or str2 is not a string)

GetItem
- Description: 
    - Takes in 
        - Object: either a tuple, string, or dictionary
        - Index: either a num (when object is a tuple or string) OR a string (when object is a dictionary)
    - If Object is a tuple: will return the thing at the specified index
    - If Object is a string: will return the string at the specified index
        - Will convert the character at the given index into a string
    - If Object is a dictionary: will return the value at the specified key 
- Ex: 
    - (1, 2)[1] -> 2
    - ~hi~[1] -> ~i~
    - {~hi~: 3}[~hi~] -> 3
- Syntax: Object[Index]
- Errors: 
    - Accessing Nil (tried to get the index of a nil value)
    - Object Not Heap Item (given object is not a dict, string or tuple)
    - Index Too Small (index is less than 0, and object is a string or a tuple)
    - Index Too Big (index too big, and object is a string or a tuple)
    - Index Not String (index is not a string when object is a dictionary)
    - Index Not Num (index is not a number when object is a string or a tuple)
    - Key Missing (index is a string that is not in the given dictionary)

SetItem
- Description: 
    - Takes in 
        - Object: either a tuple or dictionary
        - Index: either a num (when object is a tuple) OR a string (when object is a dictionary)
        - New Value: can be of any type
    - If Object is a tuple: will set the value at the specified index to the new value
    - If Object is a dictionary: 
        - will set the value at the specified key to the new value
        - if the key does not exist, will append the new key-value pair to the dictionary
- Ex: 
    - (1, 2)[1] := 3 -> resulting list will be: (1, 3)
    - ~hi~[1] := ~h~ -> error
    - {~hi~: 3}[~hi~] := 4 -> resulting dict will be {~hi~: 4}
    - {~hi~: 3}[~hello~] := 4 -> resulting dict will be {~hi~: 3, ~hello~: 4}
- Syntax: Object[Index] := NewValue
- Errors: 
    - Accessing Nil (tried to set a value of nil)
    - Object Not Dict or Tuple
    - Index Too Small (index is less than 0, and object is a tuple)
    - Index Too Big (index too big, and object a tuple)
    - Index Not Num (index is not a number when object is a tuple)
    - Index Not String (index is not a string when object is a dictionary)
    - Out of Memory (out of memory to appnd a new key-value pair to a dictionary)


## New Runtime Errors

| Error Code | Error Name           | Message                                           | Example               |
| ---------- | -------------------- | ------------------------------------------------- | --------------------- |
| 18         | err_str_not_char     | when format strings don't contain string types    | let x = 3 in ~<id>~   |   
| 19         | err_key_not_str      | dictionary keys must be strings, got key <item>   | {true: 4}             |
| 20         | err_key_missing      | key missing in dictionary, got key <string>       | {}[~key~]             |
| 21         | err_str_to_int       | cannot create an integer of string <string>       | toInt(~hi~)           |
| 22         | err_find_not_dict    | cannot use keys to access non-dictionary <item>   | true[~key~]           |
| 23         | err_not_heap_item    | expected element was not a dict, tuple, or str    | 5[1]                  |
| 24         | err_dict_get_not_str | index when getting item from a dict must be a str | {~hello~: 1}[0]       |
| 25         | err_to_int           | toInt expected numeric string                     | toInt(~hi~)           |
| 26         | err_concat_not_str   | cannot concatenate non-string                     | ~hi~ @ 2              |
| 27         | err_not_dict         | expected a dictionary                             | keys(4)               |
| 28         | err_key_exists       | dictionary contains two of the same key           | {~i~: 3, ~i~: 4}      |


## New Invariants

### Strings

- All characters are stored as SNAKEVAL chars on the heap
- All contents of a string are characters (meaning that format strings are just a construction form)
- Input for format strings can only be of a string value
- Strings are Immutable
- Format strings can't have other format strings inside (ex: `~<<x>>~` is a parse error)

### Dictionaries

- All keys must be strings
- There cannot be any duplicate keys 
- Dictionary values are mutable
- Dictionary keys are immutable and cannot be removed 


## Compilation Tags

STACK TAGS:

| Bit Pattern       | Hex tag | Mask   | Value type            |
| ----------------- | ------- | ------ | --------------------- |
| 0xWWWWWWW[www0]   | 0x0     | 0x1    | Number                |
| 0xFFFFFFF[1111]   | 0xF     | 0xF    | True                  |
| 0x7FFFFFF[1111]   | 0xF     | 0xF    | False                 |
| 0xWWWWWWW[w011]   | 0x3     | 0x7    | Forwarding pointer    |
| 0xWWWWWWW[0111]   | 0x7     | 0xF    | Character             |
| 0xWWWWWWW[w101]   | 0x5     | 0x7    | Heap value            |
| 0x0000000[0001]   | 0x1     | 0x7    | Nil                   |

HEAP METADATA TAGS:

| Bit Pattern       | Hex tag | Mask   | Value type            |
| ----------------- | ------- | ------ | --------------------- |
| 0x0000000[0010]   | 0x2     | 0xF    | Tuple                 |
| 0x0000000[0100]   | 0x4     | 0xF    | String                |
| 0x0000000[0110]   | 0x6     | 0xF    | Dictionary            |
| 0xWWWWWWW[1100]   | 0xC     | 0xF    | Closure               |
| 0xWWWWWWW[1110]   | 0xE     | 0xF    | AppendBlock           | 


## Characters: 

Character was also a new data type that was created. This is an internal data type that is not accessible to the programmer in the snek language. Programmers in the snek language can only make strings. However, the contents of strings are internally stored as characters. Instead of storing them as ASCII values, we tagged characters with an internal "character" tag to uphold the invariant that all values stored on the heap are SNAKE_VALs. If the characters were not tagged in a unique way, then during garbage collection or printing, they could be confused as either a forwarding pointer or a different data type.   

to create a SNAKEVAL character:
1. get the ASCII value of the character
2. shift the value left by 4
3. add the char tag

to get the actual character given SNAKEVAL character:
1. subtract char tag
2. shr by 4
3. use ascii mappings to get character from number


## Memory Layout

Because of the creation of two new data types, we decided to change the tag implementation that was previously upheld. Now, all things stored on the heap (closures, tuples, dictionaries, and strings) will use the same tag value: 101. All heap data blocks will have a meta-data block before the size block that will store the type of "thing" that it is. For example, a tuple (1, 2) will have the following format in memory:

Block      | Snake Value                   | Actual Value |
---------- | ----------------------------- | ------------ |
Meta Block | 0010 (tuple meta data number) | 1
Size Block | 0100                          | 2
Item 1     | 0010                          | 1
Item 2     | 0100                          | 2

### Tuples

Block                  | Snake Value             |
---------------------- | ----------------------- | 
Meta Data              | 0010 (tuple meta data ) | 
Size                   | SNAKEVALUE NUM          | 
Item 1                 | SNAKEVALUE              | 
...                    |                         |
Item N                 | SNAKEVALUE              |
Padding (if needed)    | 0                       | 

### Closures

Block                  | Snake Value                   | 
---------------------- | ----------------------------- | 
Meta Data              | 1100 (closure meta data)      | 
Arity                  | SNAKEVALUE NUM                |
Code Pointer           | SNAKEVALUE CLOSURE            |
Free Variable Number   | SNAKEVALUE NUM                | 
Free Var 1             | SNAKEVALUE                    | 
...                    |                               |
Free Var N             | SNAKEVALUE                    |
Padding (if needed)    | 0                             | 

### Strings

Block                  | Snake Value              |
---------------------- | ------------------------ | 
Meta Data              | 0100 (string meta data ) | 
Length                 | SNAKEVALUE NUM           | 
Char 1                 | SNAKEVALUE CHAR          | 
...                    |                          |
Char N                 | SNAKEVALUE CHAR          |
Padding (if needed)    | 0                        | 

### Dictionary

Block                  | Snake Value            |
---------------------- | ---------------------- | 
Meta Data              | 0110 (dict meta data ) | 
SIZE                   | SNAKEVALUE NUM         | 
Key 1                  | SNAKEVALUE STRING      | 
Value 1                | SNAKEVALUE             |
...                    |                        |
Key N                  | SNAKEVALUE STRING      | 
Value N                | SNAKEVALUE             |
Append block           | NIL or HEAP ITEM       |
Padding (if needed)    | 0                      | 

### Append Blocks (Internal Type)

Block                  | Snake Value             |
---------------------- | ----------------------- | 
Meta Data              | 1110 (append meta data) | 
SIZE                   | SNAKEVALUE NUM          | 
Key 1                  | SNAKEVALUE STRING       | 
Value 1                | SNAKEVALUE              |
...                    |                         |
Key N                  | SNAKEVALUE STRING       | 
Value N                | SNAKEVALUE              |
Append block           | NIL or HEAP ITEM        |
Padding (if needed)    | 0                       | 

To append to a dictionarty, instead of creating a whole new dictionary, the last block will be a
pointer to the new items added to the dictionary (creating a linked list in memory). If no items
have been added to a dictionary, then the append block will equal nil. 


## Internal Compiler Expressions

New expressions after parsing:
  1. EString of 'a expr list * 'a
  2. EDict of ('a expr * 'a expr) list * 'a
  3. EChar of char * 'a

New expressions after ANF: 
  1. CString of 'a immexpr list * 'a
  2. CDict of ('a immexpr * 'a immexpr) list * 'a
  3. ImmChar of char * 'a


## Garbage Collection

Because our garbage collection was seriously broken, we did not have time to fix it for this final project. Below we've outlined how garbage collection should be handled for strings and dictionaries. 

If a string needs to be garbage collected, it should be copied into the new heap just like tuples and dictionaries. 
Since a string is only made of immediate values, there is no need to recur into any of the sub-items of a string. 

If a dictionary needs to be garbage collected, in the most basic case, it should be garbage collected like a tuple, were all if its contents are copied over and all sub-expressions contained within the dictionary as keys or values should also be garbage collected. If an append-block stores additional values, then the dictionary should be flattened into one dictionary block. 

For example if a dictionary has the following memory structure: 

Dictionary Block: |
----------------- |
dict_md
size
dict_key1
dict_value1
pointer to APPEND_BLOCK_1
padding

APPEND_BLOCK_1: |
--------------- |
append_md
size
append_key1
append_value1
nil
padding

Then after it is garbage collected, it should have the following format:

Dictionary Block: |
----------------- |
dict_md
size
dict_key1
dict_value1
append_key1
append_value1
nil 
padding


Append blocks are okay to remove because they are never referenced by anything other than the dictionary that references the append block. 


# Previous Implementation Notes

To garbage collect register-allocated values, we push them onto the stack (so that our gc
finds them when it walks the stack), then we pop them off the stack when gc is done.

We don't use colored registers when unpacking closures. For example, in
    let y = 3, foo = (lambda x: x + y) in foo(4)
Function arguments (x) are still accessed based on their offset from RBP.
Free variables (y) that are stored in closures are still accessed based on their offset from RBP.

In this design, the only things that use colored registers are let-bound variables.

We also decided to desugar bblanks into bnames so that we can keep track of register allocation 
info if there are assignments within the bblank assignment.

## Known Bugs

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

## Testing

We tested register allocation manually by comparing the assembly and printstack() outputs
of running tests with naive_stack_allocation and register_allocation.
