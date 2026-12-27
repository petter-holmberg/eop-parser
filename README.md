# A functional parser for the Elements of Programming language

By Petter Holmberg, 2021/2026

This program implements a (partial) functional parser for the subset of C++
used in the book Elements of Programming (see elementsofprogramming.com).
The language description is based on Appendix B of the book.

The program serves as an example of functionally parsing a non-trivial
grammar in C++. The implementation language is C++20.

The program can interactively parse C++ procedures, structures, enums, and
templates into an abstract syntax tree. If parsing is successful, the
contents of the tree can be printed as formatted source code or as a JSON
object, and the tree can be pruned of redundant nodes.

For simplicity, no expansion of template instantiations is performed if the
parsers encounter a name that would correspond to a prior template definition.
A complete parser for the language would need to handle this case.
Comments are removed in a separate pass before parsing, so they do not
appear in the syntax tree, the formatted source code or the JSON object.

Source code can be entered over several lines. Parsing starts when the code
ends in `;` or `}` and all parentheses, brackets and braces are closed, or
after two empty lines in a row. Commands are recognised at the `>>` prompt,
not inside unfinished code.
Parse errors show the furthest position reached, with its line, column and a caret.

## File input

Use `eop_parser [-f] [-j] [-p] [-o file] input...` to parse complete source
files. For example, `eop_parser -f -j -p algorithms.h` writes
`algorithms.fmt.h` and `algorithms.h.json`, pruning before output.
Without `-f` or `-j`, files are only checked. `-o` selects an output name
for one input and one format. Errors go to stderr; remaining files are
still processed. Use `-h` for help, or no arguments for the prompt.
Source files can contain `//` comments, but not `/* */` comments or
preprocessor lines.

## Building

Use CMake 3.16 or newer and a C++20 compiler. CMake respects the selected
compiler; to select Clang explicitly, pass `-DCMAKE_CXX_COMPILER=clang++`
when configuring a fresh build directory.

```sh
cmake -S . -B build
cmake --build build --config Release
```

For MSVC, run the following in an x64 Native Tools Command Prompt for
Visual Studio:

```bat
cmake -S . -B build-msvc -G "NMake Makefiles" -DCMAKE_CXX_COMPILER=cl
cmake --build build-msvc
```

Run the tests after building:

```sh
ctest --test-dir build -C Release --output-on-failure
```

Use `build-msvc` instead of `build` for the MSVC commands above.
Tests are enabled by default; configure with `-DBUILD_TESTING=OFF` to omit them.
