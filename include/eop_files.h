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
#include <array>
#include <cstddef>
#include <filesystem>
#include <fstream>
#include <optional>
#include <ostream>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#include "eop_ast.h"
#include "eop_console.h"
#include "eop_parser.h"

inline constexpr std::string_view file_usage =
    "Usage: eop_parser [-f] [-j] [-p] [-o file] input...\n"
    "  -f  Write formatted source\n"
    "  -j  Write JSON AST\n"
    "  -p  Prune before writing\n"
    "  -o  Output name (one input, one output format)\n"
    "  -h  Show this help\n"
    "No arguments: interactive prompt.\n";

struct File_options
{
    bool format = false;
    bool json = false;
    bool prune = false;
    bool help = false;
    std::string output;
    std::vector<std::string> inputs;
    std::string error;
};

inline auto file_options(std::vector<std::string_view> const& arguments) -> File_options
{
    File_options options;
    for (std::size_t i = 0; i < arguments.size() && options.error.empty(); ++i) {
        auto const argument = arguments[i];
        if (argument == "-f") {
            options.format = true;
        } else if (argument == "-j") {
            options.json = true;
        } else if (argument == "-p") {
            options.prune = true;
        } else if (argument == "-h") {
            options.help = true;
        } else if (argument == "-o") {
            if (i + 1 == arguments.size() || arguments[i + 1].empty() || arguments[i + 1].starts_with('-')) {
                options.error = "-o requires an output file";
            } else if (!options.output.empty()) {
                options.error = "-o may only be specified once";
            } else {
                options.output = arguments[++i];
            }
        } else if (argument.starts_with('-')) {
            options.error = "Unknown option: " + std::string{argument};
        } else {
            options.inputs.emplace_back(argument);
        }
    }
    if (options.error.empty() && !options.help) {
        if (options.inputs.empty()) {
            options.error = "No input files";
        } else if (!options.output.empty() && (options.inputs.size() != 1 || options.format == options.json)) {
            options.error = "-o requires one input and exactly one of -f or -j";
        } else if (options.prune && !options.format && !options.json) {
            options.error = "-p requires -f or -j";
        }
    }
    return options;
}

inline auto output_name(std::filesystem::path input, bool json) -> std::filesystem::path
{
    if (json) {
        input += ".json";
    } else {
        input.replace_filename(input.stem().string() + ".fmt" + input.extension().string());
    }
    return input;
}

inline auto protected_output(std::filesystem::path const& output,
                             std::vector<std::string> const& inputs) -> bool
{
    return std::ranges::any_of(inputs, [&output](auto const& input)
    {
        std::error_code error;
        auto const same = std::filesystem::equivalent(output, input, error);
        return !error && same;
    });
}

inline auto read_source(std::string const& name, std::ostream& errors) -> std::optional<std::string>
{
    std::optional<std::string> source;
    std::error_code error;
    if (!std::filesystem::is_directory(name, error)) {
        std::ifstream file{name, std::ios::binary};
        if (file) {
            std::string text;
            std::array<char, 4096> buffer;
            while (file.read(buffer.data(), static_cast<std::streamsize>(buffer.size())) || file.gcount() > 0) {
                text.append(buffer.data(), static_cast<std::size_t>(file.gcount()));
            }
            if (file.eof() && !file.bad()) {
                source = std::move(text);
            }
        }
    }
    if (!source) {
        errors << name << ": Cannot read input file\n";
    }
    return source;
}

using File_outputs = std::vector<std::pair<std::filesystem::path, std::string>>;

inline auto file_outputs(std::string const& name, Eop const& value, File_options const& options) -> File_outputs
{
    auto const tree = [&]
    {
        if (options.prune) {
            Eval eval;
            return prune(value, eval);
        } else {
            return value;
        }
    }();
    File_outputs results;
    if (options.format) {
        results.emplace_back(options.output.empty() ? output_name(name, false) :
            std::filesystem::path{options.output}, fmt(tree));
    }
    if (options.json) {
        results.emplace_back(options.output.empty() ? output_name(name, true) :
            std::filesystem::path{options.output}, json(tree));
    }
    return results;
}

inline auto write_output(std::filesystem::path const& path, std::string const& text,
                         File_options const& options, std::ostream& errors) -> bool
{
    bool written = false;
    if (protected_output(path, options.inputs)) {
        errors << path.string() << ": Refusing to overwrite an input file\n";
    } else {
        std::ofstream target{path, std::ios::binary};
        target << text;
        target.close();
        written = static_cast<bool>(target);
        if (!written) {
            errors << path.string() << ": Cannot write output file\n";
        }
    }
    return written;
}

inline auto process_file(std::string const& name, File_options const& options,
                         std::ostream& output, std::ostream& errors) -> bool
{
    bool passed = false;
    if (auto const source = read_source(name, errors)) {
        auto const clean = remove_comments(*source);
        auto const parsed = token(eop_declaration_list)(clean);
        if (!parsed || !parsed->second.empty()) {
            errors << name << ": " << parse_error(*source, clean, parsed.position(clean)) << '\n';
        } else {
            auto const results = file_outputs(name, parsed->first, options);
            passed = true;
            for (auto const& [path, text] : results) {
                passed = write_output(path, text, options, errors) && passed;
            }
            if (passed) {
                output << name << ": Parsed successfully";
                for (auto const& [path, text] : results) {
                    output << "; wrote " << path.string();
                }
                output << '\n';
            }
        }
    }
    return passed;
}

inline auto process_files(File_options const& options, std::ostream& output, std::ostream& errors) -> int
{
    bool passed = true;
    for (auto const& name : options.inputs) {
        passed = process_file(name, options, output, errors) && passed;
    }
    return passed ? 0 : 1;
}
