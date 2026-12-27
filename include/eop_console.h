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
