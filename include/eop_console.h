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

#pragma once

#include <algorithm>
#include <string>
#include <string_view>

#include "eop_parser.h"

inline bool source_complete(std::string_view source)
{
    auto const text = remove_comments(source);
    auto const end = text.find_last_not_of(" \t\r\n\v\f");
    auto const closed = [&text](char open, char close)
        {
            return std::ranges::count(text, open) <= std::ranges::count(text, close);
        };
    return end != std::string::npos && (text[end] == ';' || text[end] == '}') &&
        closed('(', ')') && closed('[', ']') && closed('{', '}');
}

inline bool entry_finished(std::string_view source)
{
    return source == "?\n" || source == "q\n" || source == "f\n" ||
        source == "j\n" || source == "p\n" ||
        source_complete(source) || source.ends_with("\n\n\n");
}

struct Parse_position
{
    std::size_t line;
    std::size_t column;
    std::string_view source_line;
    std::string caret;
};

inline auto parse_position(std::string_view source, std::string_view uncommented,
                           std::string_view remaining) -> Parse_position
{
    auto consumed = uncommented.substr(0, uncommented.size() - remaining.size());
    if (remaining.find_first_not_of(" \t\r\n\v\f") == std::string_view::npos) {
        auto const end = consumed.find_last_not_of(" \t\r\n\v\f");
        consumed = consumed.substr(0, end == std::string_view::npos ? 0 : end + 1);
    } else if (!consumed.empty()) {
        // A rejected compound operator may have matched a shorter prefix.
        constexpr std::string_view operators[]{"==", "!=", "<=", ">=", "&&", "||", "++", "--",
            "+=", "-=", "*=", "/=", "%=", "->", "<<", ">>"};
        auto const pair = uncommented.substr(consumed.size() - 1, 2);
        if (std::ranges::find(operators, pair) != std::end(operators)) {
            consumed.remove_suffix(1);
        }
    }
    auto const line = 1 + static_cast<std::size_t>(std::ranges::count(consumed, '\n'));
    auto const start = consumed.find_last_of('\n');
    auto const column = consumed.size() - (start == std::string_view::npos ? 0 : start + 1) + 1;
    auto original = source;
    for (std::size_t i = 1; i < line; ++i) {
        original.remove_prefix(original.find('\n') + 1);
    }
    auto text = original.substr(0, original.find('\n'));
    if (text.ends_with('\r')) {
        text.remove_suffix(1);
    }
    std::string caret{ text.substr(0, column - 1) };
    std::ranges::replace_if(caret, [](char ch){ return ch != '\t'; }, ' ');
    caret += '^';
    return {line, column, text, caret};
}

inline auto parse_error(std::string_view source, std::string_view uncommented,
                        std::string_view remaining) -> std::string
{
    auto const position = parse_position(source, uncommented, remaining);
    return "Error: Parsing failed at line " + std::to_string(position.line) +
        ", column " + std::to_string(position.column) + ":\n" +
        std::string{position.source_line} + '\n' + position.caret;
}
