/*
This is free and unencumbered software released into the public domain.

Anyone is free to copy, modify, publish, use, compile, sell, or
distribute this software, either in source code form or as a compiled
binary, for any purpose, commercial or non-commercial, and by any
means.

In jurisdictions that recognize copyright laws, the author or authors
of this software dedicate any and all copyright interest in the
software to the public domain. We make this dedication for the benefit
of the public at large and to the detriment of our heirs and
successors. We intend this dedication to be an overt act of
relinquishment in perpetuity of all present and future rights to this
software under copyright law.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
IN NO EVENT SHALL THE AUTHORS BE LIABLE FOR ANY CLAIM, DAMAGES OR
OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE,
ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
OTHER DEALINGS IN THE SOFTWARE.

For more information, please refer to <http://unlicense.org>
*/

#include <iostream>

#include "eop_ast.h"
#include "eop_parser.h"
#include "eop_console.h"
#include "eop_files.h"

std::string fmt(Parsed_t<Eop> const& x)
{
    if (x) {
        return fmt(x->first);
    } else {
        return "Error: No parsed object!";
    }
}

std::string json(Parsed_t<Eop> const& x)
{
    if (x) {
        return json(x->first);
    } else {
        return "null";
    }
}

auto read_entry(std::istream& input, std::ostream& output) -> std::string
{
    std::string source;
    std::string line;
    auto const blank = [](std::string_view text)
        {
            return remove_comments(text).find_first_not_of(" \t\r\n\v\f") == std::string::npos;
        };
    output << "\n\n>> ";
    while (!entry_finished(source) && std::getline(input, line)) {
        source = blank(source) ? line + '\n' : source + line + '\n';
        if (!entry_finished(source)) {
            output << (blank(source) ? ">> " : ".. ");
        }
    }
    return source;
}

int prompt()
{
    std::string help{
        "Enter source code or one of the following commands:\n"
        "   ? : help\n"
        "   q : quit\n"
        "   f : format code\n"
        "   j : json-format AST\n"
        "   p : prune AST\n"
        "Source code can span several lines. It is parsed when it ends in ; or } and all\n"
        "brackets are closed, or after two empty lines. Commands only work at the >> prompt."
    };

    std::cout << help;

    Parsed_t<Eop> result;

    bool finished = false;
    while (!finished)
    {
        auto const input = read_entry(std::cin, std::cout);
        if (remove_comments(input).find_first_not_of(" \t\r\n\v\f") == std::string::npos || input == "q\n") {
            finished = true;
        } else if (input == "?\n") {
            std::cout << '\n' << help;
        } else if (input == "f\n") {
            std::cout << '\n' << fmt(result);
        } else if (input == "j\n") {
            std::cout << '\n' << json(result);
        } else if (input == "p\n") {
            if (result) {
                Eval eval;
                result->first = prune(result->first, eval);
                std::cout << "\nPruning successful!";
            } else {
                std::cout << "\nError: No AST to parse!";
            }
        } else {
            auto const uncommented = remove_comments(input);
            auto ans = token(eop_declaration)(uncommented);
            if (ans && ans->second.empty()) {
                std::cout << "\nParsing successful!";
                result = {{ans->first, {}}};
            } else {
                std::cout << '\n' << parse_error(input, uncommented, ans.position(uncommented));
            }
        }
    }

    return 0;
}

int main(int argc, char** argv)
{
    if (argc == 1) {
        return prompt();
    } else {
        auto const options = file_options(std::vector<std::string_view>{argv + 1, argv + argc});
        if (!options.error.empty()) {
            std::cerr << options.error << '\n' << file_usage;
            return 2;
        } else if (options.help) {
            std::cout << file_usage;
            return 0;
        } else {
            return process_files(options, std::cout, std::cerr);
        }
    }
}
