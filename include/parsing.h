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

#include <cctype>
#include <concepts>
#include <functional>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <type_traits>
#include <utility>

// Basic definitions

template <typename T>
class Parsed_t : public std::optional<std::pair<T, std::string_view>>
{
    using Base = std::optional<std::pair<T, std::string_view>>;
    std::string_view reached;

public:
    using typename Base::value_type;
    using Base::Base;

    constexpr Parsed_t() = default;
    constexpr Parsed_t(value_type const& value) : Base(value), reached(value.second) {}
    constexpr Parsed_t(value_type&& value) : Base(std::move(value)), reached((*this)->second) {}
    constexpr explicit Parsed_t(std::string_view input) : reached(input) {}
    constexpr Parsed_t(Parsed_t&& result, std::string_view input)
        : Base(std::move(static_cast<Base&>(result))),
          reached(result.position(input).size() < input.size() ? result.position(input) : input)
    {}

    template <typename U>
    requires std::convertible_to<U, T>
    constexpr Parsed_t(Parsed_t<U> const& other)
        : Base(static_cast<typename Parsed_t<U>::Base const&>(other)),
          reached(other.furthest().value_or(std::string_view{}))
    {}

    constexpr auto furthest() const -> std::optional<std::string_view>
    {
        if (reached.data()) {
            return reached;
        } else if (*this) {
            return (*this)->second;
        } else {
            return {};
        }
    }

    constexpr auto position(std::string_view input) const -> std::string_view
    {
        return furthest().value_or(input);
    }

    friend constexpr bool operator==(Parsed_t const& a, Parsed_t const& b)
    {
        return static_cast<Base const&>(a) == static_cast<Base const&>(b) &&
            a.furthest() == b.furthest();
    }

    template <typename> friend class Parsed_t;
};

template <typename T>
constexpr auto failure(std::string_view input) -> Parsed_t<T>
{
    return Parsed_t<T>{input};
}

template <typename T>
constexpr auto progressed(Parsed_t<T> result, std::string_view input) -> Parsed_t<T>
{
    return Parsed_t<T>{std::move(result), input};
}

template <typename P>
concept Parser =
    std::regular_invocable<P, std::string_view> &&
    requires (std::invoke_result_t<P, std::string_view> result) {
        std::same_as<
            decltype(result),
            Parsed_t<typename decltype(result)::value_type::first_type>>;
    };

template <Parser P>
using Parser_result_t = std::invoke_result_t<P, std::string_view>;

template <Parser P>
using Parser_value_t = typename Parser_result_t<P>::value_type::first_type;

template <typename F, typename... Args>
concept Parser_combinator =
    std::regular_invocable<F, Args...> &&
    Parser<std::invoke_result_t<F, Args...>>;

template <typename F, typename... Args>
requires Parser_combinator<F, Args...>
using Parser_combinator_value_t = std::invoke_result_t<F, Args...>;

inline constexpr auto
item = [](std::string_view input) -> Parsed_t<char>
{
    if (input.empty()) {
        return failure<char>(input);
    } else {
        return {{input[0], input.substr(1)}};
    }
};

// Sequencing parsers

template <typename T>
constexpr Parser auto
unit(T const& thing)
{
    return [thing](std::string_view input) -> Parsed_t<T>
    {
        return {{thing, input}};
    };
}

template <Parser P, Parser_combinator<Parser_value_t<P>> F>
constexpr Parser auto
operator&(P parser, F func)
{
    using Parser_t = Parser_combinator_value_t<F, Parser_value_t<P>>;
    return [=](std::string_view input) -> Parser_result_t<Parser_t>
    {
        if (auto const& result = std::invoke(parser, input)) {
            return progressed(std::invoke(std::invoke(func, result->first), result->second),
                              result.position(input));
        } else {
            return failure<Parser_value_t<Parser_t>>(result.position(input));
        }
    };
}

constexpr Parser auto
chain(Parser auto parser, auto... funcs)
{
    if constexpr (std::is_pointer_v<decltype(parser)>) {
        return ([parser](auto input){ return std::invoke(parser, input); } & ... & funcs);
    } else {
        return (parser & ... & funcs);
    }
}

static_assert(
    chain(unit('y'), [](auto){ return item; })("x") == item("x"),
    "unit<T> must be a left identity element for chain"
);
static_assert(
    chain(item, unit<char>)("x") == item("x"),
    "unit<T> must be a right identity element for chain"
);
static_assert(
    chain(chain(item, [](auto){ return unit(item); }), [](auto){ return unit(item); })("xyz") ==
    chain(item, [](auto){ return chain(unit(item), [](auto){ return unit(item); }); })("xyz"),
    "chain must be associative"
);

inline constexpr auto papply = []<typename F, typename... Args>(F&& f, Args&&... args)
{
    if constexpr (std::invocable<F, Args...>) {
        return std::invoke(std::forward<F>(f), std::forward<Args>(args)...);
    } else {
        return std::bind_front(std::forward<F>(f), std::forward<Args>(args)...);
    }
};

template <Parser P, Parser Q>
constexpr Parser auto
operator^(P p, Q q)
{
    using Result_t = std::invoke_result_t<decltype(papply), Parser_value_t<P>, Parser_value_t<Q>>;
    return [=](std::string_view input) -> Parsed_t<Result_t>
    {
        if (auto const& pr = std::invoke(p, input)) {
            if (auto const& qr = std::invoke(q, pr->second)) {
                return progressed(progressed(Parsed_t<Result_t>{{papply(pr->first, qr->first), qr->second}},
                                             qr.position(pr->second)), pr.position(input));
            } else {
                return progressed(failure<Result_t>(qr.position(pr->second)), pr.position(input));
            }
        } else {
            return failure<Result_t>(pr.position(input));
        }
    };
}

template <typename F, Parser... Ps>
requires std::regular_invocable<F, Parser_value_t<Ps>...>
constexpr Parser auto
sequence(F func, Ps... parsers)
{
    if constexpr (sizeof...(Ps) == 0) {
        return unit(func);
    } else {
        constexpr bool applies_early = []<std::size_t... I>(std::index_sequence<I...>)
        {
            return ([]<std::size_t... J>(std::index_sequence<J...>)
            {
                return std::invocable<F, Parser_value_t<std::tuple_element_t<J, std::tuple<Ps...>>>...> ||
                    std::invocable<F const&, Parser_value_t<std::tuple_element_t<J, std::tuple<Ps...>>> const&...>;
            }(std::make_index_sequence<I + 1>{}) || ...);
        }(std::make_index_sequence<sizeof...(Ps) - 1>{});

        // Preserve callbacks that apply before the last parser, rather than curry.
        if constexpr (applies_early) {
            return (unit(func) ^ ... ^ parsers);
        } else {
            return [func, parser_tuple = std::tuple{parsers...}](std::string_view input)
                -> Parsed_t<std::invoke_result_t<F, Parser_value_t<Ps>...>>
            {
                auto parse = [&]<std::size_t I>(auto const& self, std::string_view rest, auto const&... values)
                    -> Parsed_t<std::invoke_result_t<F, Parser_value_t<Ps>...>>
                {
                    if constexpr (I == sizeof...(Ps)) {
                        return {{std::invoke(func, values...), rest}};
                    } else {
                        if (auto const& result = std::invoke(std::get<I>(parser_tuple), rest)) {
                            return progressed(self.template operator()<I + 1>(self, result->second, values..., result->first),
                                              result.position(rest));
                        } else {
                            return failure<std::invoke_result_t<F, Parser_value_t<Ps>...>>(result.position(rest));
                        }
                    }
                };
                return parse.template operator()<0>(parse, input);
            };
        }
    }
}

template <typename T, Parser P, std::regular_invocable<T, Parser_value_t<P>> F>
requires std::convertible_to<std::invoke_result_t<F, T, Parser_value_t<P>>, T>
class reduce_many
{
    T init; P parser; F func;

public:

    constexpr
    reduce_many(T const& thing, P const& p, F const& fn)
        : init{thing}, parser{p}, func{fn}
    {}

    constexpr auto
    operator()(std::string_view input) const -> Parsed_t<T>
    {
        if (auto const& result = std::invoke(parser, input)) {
            return progressed(reduce_many{std::invoke(func, init, result->first), parser, func}(result->second),
                              result.position(input));
        } else {
            return progressed(Parsed_t<T>{{init, input}}, result.position(input));
        }
    }
};

template <Parser P>
requires std::same_as<Parser_value_t<P>, char>
constexpr Parser auto
many(P parser)
{
    return reduce_many(
        std::string{},
        parser,
        [](std::string const& st, char ch){ return st + ch; }
    );
}

template <Parser P>
requires std::same_as<Parser_value_t<P>, char>
constexpr Parser auto
some(P parser)
{
    return sequence(
        [](char ch, std::string const& st){ return std::string(1, ch) + st; },
        parser,
        many(parser)
    );
}

// Making choices

template <typename T>
inline constexpr auto
empty = [](std::string_view input) -> Parsed_t<T>
{
    return failure<T>(input);
};

template <Parser P, Parser Q>
requires std::convertible_to<Parser_value_t<P>, Parser_value_t<Q>>
constexpr Parser auto
operator|(P p, Q q)
{
    return [=](std::string_view input) -> Parser_result_t<Q>
    {
        if (auto const& result = std::invoke(p, input)) {
            return result;
        } else {
            return progressed(std::invoke(q, input), result.position(input));
        }
    };
}

constexpr Parser auto
choice(Parser auto parser, Parser auto... parsers)
{
    if constexpr (sizeof...(parsers) == 0) {
        if constexpr (std::is_pointer_v<decltype(parser)>) {
            return [parser](auto input){ return std::invoke(parser, input); };
        } else {
            return parser;
        }
    } else if constexpr ((std::same_as<Parser_result_t<decltype(parser)>, Parser_result_t<decltype(parsers)>> && ...)) {
        return [parser_tuple = std::tuple{parser, parsers...}](std::string_view input)
            -> Parser_result_t<decltype(parser)>
        {
            auto choose = [&]<std::size_t I>(auto const& self) -> Parser_result_t<decltype(parser)>
            {
                if constexpr (I == sizeof...(parsers)) {
                    return std::invoke(std::get<I>(parser_tuple), input);
                } else {
                    if (auto const& result = std::invoke(std::get<I>(parser_tuple), input)) {
                        return result;
                    } else {
                        return progressed(self.template operator()<I + 1>(self), result.position(input));
                    }
                }
            };
            return choose.template operator()<0>(choose);
        };
    } else {
        // The fold performs each intermediate result conversion.
        if constexpr (std::is_pointer_v<decltype(parser)>) {
            return ([parser](auto input){ return std::invoke(parser, input); } | ... | parsers);
        } else {
            return (parser | ... | parsers);
        }
    }
}

static_assert(
    choice(empty<char>, item)("x") == item("x"),
    "empty<T> must be an identity element for choice"
);

template <Parser P, Parser Q>
constexpr Parser auto
pass_empty(P p, Q q)
{
    return [=](std::string_view input) -> Parser_result_t<Q>
    {
        if (auto const& result = std::invoke(p, input)) {
            return failure<Parser_value_t<Q>>(input);
        } else {
            return progressed(std::invoke(q, input), result.position(input));
        }
    };
}

// Derived primitives

constexpr Parser auto
skip(Parser auto p, Parser auto q)
{
    // The continuation gets a fresh copy, independent of the fallback's state.
    return [p, followed = q, q](std::string_view input) -> Parser_result_t<decltype(q)>
    {
        if (auto const& prefix = std::invoke(p, input)) {
            if (auto const& result = std::invoke(decltype(q)(followed), prefix->second)) {
                return progressed(result, prefix.position(input));
            } else {
                return progressed(progressed(std::invoke(q, input), result.position(prefix->second)),
                                  prefix.position(input));
            }
        } else {
            return progressed(std::invoke(q, input), prefix.position(input));
        }
    };
}

template <typename Pr, Parser P = decltype(item)>
requires std::predicate<Pr, Parser_value_t<P>>
constexpr Parser auto
satisfy(Pr pred, P parser = item)
{
    return [pred, parser](std::string_view input) -> Parsed_t<Parser_value_t<P>>
    {
        if (auto const& result = std::invoke(parser, input)) {
            return [pred, th = result->first, input, point = result.position(input)](std::string_view rest) -> Parsed_t<Parser_value_t<P>>
            {
                if (std::invoke(pred, th)) {
                    return progressed(Parsed_t<Parser_value_t<P>>{{th, rest}}, point);
                } else {
                    return failure<Parser_value_t<P>>(input);
                }
            }(result->second);
        } else {
            return failure<Parser_value_t<P>>(result.position(input));
        }
    };
}

template <Parser P>
constexpr Parser auto
maybe(P parser)
{
    return [parser](std::string_view input) -> Parsed_t<std::optional<Parser_value_t<P>>>
    {
        if (auto const& result = chain(parser, [](auto const& thing){ return unit(std::optional{thing}); })(input)) {
            return result;
        } else {
            return progressed(unit(std::optional<Parser_value_t<P>>{})(input), result.position(input));
        }
    };
}

constexpr Parser auto
digit = satisfy([](char x){ return x >= '0' && x <= '9'; });

constexpr Parser auto
lower = satisfy([](char x){ return x >= 'a' && x <= 'z'; });

constexpr Parser auto
upper = satisfy([](char x){ return x >= 'A' && x <= 'Z'; });

constexpr Parser auto
letter = choice(lower, upper);

constexpr Parser auto
alphanum = choice(letter, digit);

constexpr Parser auto
symbol(char x)
{
    return satisfy([x](char y){ return x == y; });
}

constexpr Parser auto
str(std::string_view match)
{
    return [match](std::string_view input) -> Parsed_t<std::string>
    {
        if (input.starts_with(match)) {
            return {{
                std::string{match}, {input.begin() + match.size(), input.end()}
            }};
        } else {
            return failure<std::string>(input);
        }
    };
}
static_assert(Parser_combinator<decltype(str), std::string_view>);

//  Handling spacing

inline constexpr Parser auto space = satisfy(::isspace);

inline Parser auto whitespace = many(space);

inline Parser auto eol = choice(str("\r\n"), str("\r"), str("\n"));

inline Parser auto separator = choice(eol, sequence([](auto ch){ return std::string(1, ch); }, space));

constexpr Parser auto
token(Parser auto parser)
{
    return [parser, spaces = whitespace](std::string_view input) -> Parser_result_t<decltype(parser)>
    {
        if (auto const& leading = spaces(input)) {
            if (auto const& result = std::invoke(parser, leading->second)) {
                if (auto const& rest = spaces(result->second)) {
                    return progressed(progressed(progressed(Parser_result_t<decltype(parser)>{{
                        std::invoke([](auto const& thing, auto){ return thing; }, result->first, rest->first),
                        rest->second}}, rest.position(result->second)), result.position(leading->second)),
                        leading.position(input));
                } else {
                    return progressed(progressed(failure<Parser_value_t<decltype(parser)>>(rest.position(result->second)),
                                                  result.position(leading->second)), leading.position(input));
                }
            } else {
                return progressed(failure<Parser_value_t<decltype(parser)>>(result.position(leading->second)),
                                  leading.position(input));
            }
        } else {
            return failure<Parser_value_t<decltype(parser)>>(leading.position(input));
        }
    };
}
