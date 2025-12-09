# Monkey Programming Language Interpreter

A tree-walking interpreter for the Monkey programming language, written in Go. This project is based on the book [**Writing An Interpreter In Go**](https://interpreterbook.com/) by Thorsten Ball.

## About

Monkey is a programming language designed to learn about interpreters, parsers, and language implementation. This interpreter implementation includes a lexer, parser, AST (Abstract Syntax Tree), and an evaluator that executes Monkey code.

## Features

The Monkey language supports:

- **Variable bindings**: `let` statements for defining variables
- **Integers and booleans**: `5`, `10`, `true`, `false`
- **Arithmetic expressions**: `+`, `-`, `*`, `/`
- **Comparison operators**: `==`, `!=`, `<`, `>`
- **Prefix operators**: `!`, `-`
- **Conditional expressions**: `if` / `else`
- **Functions**: First-class and higher-order functions
- **Closures**: Functions that capture their environment
- **Strings**: String literals and concatenation
- **Arrays**: Dynamic arrays with index access
- **Hash maps**: Key-value data structures
- **Built-in functions**: `len()`, `first()`, `last()`, `rest()`, `push()`, `puts()`

## Installation

Make sure you have Go installed (version 1.24.3 or higher).

```bash
git clone https://github.com/bgics/monkey.git
cd monkey
go build
```

## Usage

### Starting the REPL

Run the interpreter to start an interactive REPL (Read-Eval-Print Loop):

```bash
./monkey
```

You'll be greeted with:

```
Hello <username>! This is the Monkey programming language!
Feel free to type in commands
>>
```

### Example Code

#### Variables and Arithmetic

```javascript
>> let a = 5;
>> let b = 10;
>> a + b
15
>> a * b
50
```

#### Functions

```javascript
>> let add = fn(x, y) { x + y; };
>> add(5, 5)
10

>> let multiply = fn(x, y) { x * y; };
>> multiply(5, 5)
25
```

#### Higher-Order Functions

```javascript
>> let applyFunc = fn(func, x, y) { func(x, y); };
>> applyFunc(add, 2, 3)
5
```

#### Closures

```javascript
>> let newAdder = fn(x) { fn(y) { x + y }; };
>> let addTwo = newAdder(2);
>> addTwo(3)
5
```

#### Conditionals

```javascript
>> let max = fn(a, b) { if (a > b) { a } else { b } };
>> max(5, 10)
10
```

#### Strings

```javascript
>> let greeting = "Hello, " + "World!";
>> greeting
Hello, World!
>> len("Hello")
5
```

#### Arrays

```javascript
>> let myArray = [1, 2, 3, 4, 5];
>> myArray[0]
1
>> first(myArray)
1
>> last(myArray)
5
>> rest(myArray)
[2, 3, 4, 5]
>> push(myArray, 6)
[1, 2, 3, 4, 5, 6]
```

#### Hash Maps

```javascript
>> let person = {"name": "John", "age": 30};
>> person["name"]
John
>> person["age"]
30
```

#### Built-in Functions

```javascript
>> len("hello")
5
>> len([1, 2, 3])
3
>> puts("Hello, World!")
Hello, World!
```

## Building and Testing

### Build the Project

```bash
go build
```

### Run Tests

```bash
go test ./...
```

### Run Tests with Verbose Output

```bash
go test ./... -v
```

## Project Structure

```
.
├── ast/              # Abstract Syntax Tree definitions
├── evaluator/        # Tree-walking evaluator and built-in functions
├── lexer/            # Lexical analyzer (tokenizer)
├── object/           # Object system and environment
├── parser/           # Parser (tokens to AST)
├── repl/             # Read-Eval-Print Loop
├── token/            # Token definitions
├── main.go           # Entry point
└── go.mod            # Go module definition
```

## Language Components

- **Lexer**: Converts source code into tokens
- **Parser**: Builds an Abstract Syntax Tree from tokens
- **AST**: Represents the program structure
- **Evaluator**: Walks the AST and evaluates expressions
- **Object System**: Represents values in the language (integers, booleans, functions, etc.)
- **Environment**: Stores variable bindings

## Credits

This interpreter is based on the book [**Writing An Interpreter In Go**](https://interpreterbook.com/) by Thorsten Ball. The book provides an excellent guide to building interpreters from scratch.

## License

This project is for educational purposes, following the concepts from the book.
