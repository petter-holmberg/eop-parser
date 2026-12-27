#include <iostream>
#include <vector>

#include "parsing.h"

constexpr auto constant = []{ return 7; };
static_assert(std::same_as<Parser_value_t<decltype(sequence(constant))>, std::remove_cv_t<decltype(constant)>>);
static_assert(sequence(constant)("abc")->first() == 7);
static_assert(sequence(constant)("abc")->second == "abc");
static_assert(std::same_as<decltype(choice(item)), std::remove_cv_t<decltype(item)>>);
static_assert(choice(item)("abc") == item("abc"));
static_assert(choice(unit(1), unit(2))("abc")->first == 1);
static_assert(!choice(empty<int>, empty<int>)("abc"));
static_assert(sequence([](char a, char b){ return int(a) + int(b); }, item, item)("abc")->second == "c");
static_assert(!sequence([](char, char){ return 1; }, item, empty<char>)("abc"));
static_assert(sequence(
    [](auto, auto, auto, auto, auto, auto, auto, auto, auto){ return 9; },
    item, item, item, item, item, item, item, item, item
)("abcdefghi!")->second == "!");

constexpr auto pointer_parser(std::string_view input) -> Parsed_t<int>
{
    return {{3, input}};
}
static_assert(choice(pointer_parser)("abc")->first == 3);

struct Nonassignable
{
    int value;
    constexpr explicit Nonassignable(int x) : value{x} {}
    constexpr Nonassignable(Nonassignable const&) = default;
    Nonassignable& operator=(Nonassignable const&) = delete;
};
static_assert(sequence(
    [](Nonassignable const& a, Nonassignable const& b){ return a.value + b.value; },
    unit(Nonassignable{1}), unit(Nonassignable{2})
)("")->first == 3);
static_assert(choice(unit(Nonassignable{1}), unit(Nonassignable{2}))("")->first.value == 1);

struct First { int value; };
struct Second
{
    int value;
    constexpr Second(First x) : value{x.value + 1} {}
};
struct Last
{
    int value;
    constexpr Last(Second x) : value{x.value + 1} {}
};
static_assert(choice(unit(First{1}), empty<Second>, empty<Last>)("")->first.value == 3);

struct Applied
{
    constexpr int operator()(char) const { return 42; }
};
struct Overloaded
{
    constexpr Applied operator()(char) const { return {}; }
    constexpr int operator()(char, char) const { return 0; }
};
static_assert(sequence(Overloaded{}, item, item)("ab")->first == 42);

constexpr auto variadic = [](auto...){ return 1; };
static_assert(std::same_as<
    Parser_result_t<decltype(sequence(variadic, item, item))>,
    Parser_result_t<decltype(unit(variadic) ^ item ^ item)>
>);

constexpr auto reference_skip(Parser auto p, Parser auto q)
{
    return choice(chain(p, [q](auto){ return q; }), q);
}

template <typename Pr, Parser P>
constexpr auto reference_satisfy(Pr pred, P parser)
{
    return chain(parser, [pred](auto const& th)
    {
        return [pred, th](std::string_view input) -> Parsed_t<Parser_value_t<P>>
        {
            if (std::invoke(pred, th)) {
                return {{th, input}};
            } else {
                return {};
            }
        };
    });
}

constexpr auto reference_token(Parser auto parser)
{
    return sequence([](auto, auto const& thing, auto){ return thing; }, whitespace, parser, whitespace);
}

template <Parser P>
constexpr auto reference_maybe(P parser)
{
    return [parser](std::string_view input) -> Parsed_t<std::optional<Parser_value_t<P>>>
    {
        return choice(
            chain(parser, [](auto const& thing){ return unit(std::optional{thing}); }),
            unit(std::optional<Parser_value_t<P>>{})
        )(input);
    };
}

static_assert(maybe(item)("abc")->first.value() == 'a');
static_assert(maybe(item)("abc")->second == "bc");
static_assert(!maybe(empty<char>)("abc")->first);
static_assert(maybe(empty<char>)("abc")->second == "abc");
static_assert(maybe(pointer_parser)("abc")->first.value() == 3);
static_assert(maybe(unit(Nonassignable{1}))("")->first->value == 1);
static_assert(maybe(sequence([](char, char){ return 1; }, symbol('a'), symbol('b')))("ac")->second == "ac");
static_assert(!maybe(sequence([](char, char){ return 1; }, symbol('a'), symbol('b')))("ac")->first);

static_assert(skip(symbol(' '), symbol(' '))(" x")->second == "x");
static_assert(skip(symbol(' '), symbol('x'))(" x!")->second == "!");
static_assert(skip(symbol(' '), symbol('x'))("x!")->second == "!");
static_assert(!skip(symbol(' '), symbol('x'))(" y"));
static_assert(satisfy([](char x){ return x == 'x'; })("x!")->second == "!");
static_assert(!satisfy([](char x){ return x == 'x'; })("y!"));
static_assert(!satisfy([](char){ return true; })(""));
static_assert(satisfy([](Nonassignable const& x){ return x.value == 1; }, unit(Nonassignable{1}))("")->first.value == 1);

struct InvocationCategory
{
    constexpr auto operator()(std::string_view input) const& -> Parsed_t<int> { return {{1, input}}; }
    constexpr auto operator()(std::string_view input) && -> Parsed_t<int> { return {{2, input}}; }
};
static_assert(skip(unit(0), InvocationCategory{})("")->first == 2);
static_assert(skip(empty<int>, InvocationCategory{})("")->first == 1);
static_assert(maybe(InvocationCategory{})("")->first.value() == 1);

struct StatefulParser
{
    mutable int calls = 0;
    auto operator()(std::string_view input) const -> Parsed_t<int>
    {
        ++calls;
        if (input.starts_with("fallback")) {
            return {};
        } else {
            return {{calls, input}};
        }
    }
};

struct FreshPredicate
{
    mutable int calls = 0;
    bool operator()(char) const { return ++calls == 1; }
};

struct CopySensitive
{
    int generation;
    constexpr explicit CopySensitive(int x) : generation{x} {}
    constexpr CopySensitive(CopySensitive const& x) : generation{x.generation + 1} {}
    CopySensitive& operator=(CopySensitive const&) = delete;
};

constexpr auto copied_value(std::string_view input) -> Parsed_t<CopySensitive>
{
    return {{CopySensitive{0}, input}};
}

static_assert(satisfy([](auto const&){ return true; }, copied_value)("")->first.generation ==
              reference_satisfy([](auto const&){ return true; }, copied_value)("")->first.generation);
static_assert(maybe(copied_value)("")->first->generation == reference_maybe(copied_value)("")->first->generation);

constexpr auto partial = sequence([](char, char){ return 1; }, symbol('a'), symbol('b'));
static_assert(partial("ac").position("ac") == "c");
static_assert(choice(partial, unit(0))("ac")->second == "ac");
static_assert(choice(partial, unit(0))("ac").position("ac") == "c");
static_assert(maybe(partial)("ac").position("ac") == "c");
static_assert(reduce_many(0, partial, [](int n, int){ return n + 1; })("abac").position("abac") == "c");
static_assert(satisfy([](int){ return false; }, partial)("ab").position("ab") == "ab");
static_assert(pass_empty(partial, unit(0))("ab").position("ab") == "ab");
static_assert(str("==")("=x").position("=x") == "=x");
static_assert(choice(empty<int>, partial)("ac") == partial("ac"));
static_assert(chain(unit(0), [](int){ return partial; })("ac") == partial("ac"));
static_assert(chain(partial, unit<int>)("ac") == partial("ac"));
static_assert(chain(chain(symbol('a'), [](char){ return symbol('b'); }), [](char){ return symbol('c'); })("abx") ==
    chain(symbol('a'), [](char){ return chain(symbol('b'), [](char){ return symbol('c'); }); })("abx"));

int main()
{
    std::vector<int> calls;
    auto first = [&calls](std::string_view input) -> Parsed_t<char>
    {
        calls.push_back(1);
        return item(input);
    };
    auto failed = [&calls](std::string_view) -> Parsed_t<char>
    {
        calls.push_back(2);
        return {};
    };
    auto last = [&calls](std::string_view input) -> Parsed_t<char>
    {
        calls.push_back(3);
        return item(input);
    };
    auto callback = [&calls](char, char, char){ calls.push_back(4); return 1; };
    bool const failed_in_order = !sequence(callback, first, failed, last)("abc") &&
        calls == std::vector<int>{1, 2};

    calls.clear();
    auto const chosen = choice(failed, first, last)("abc");
    bool const chose_in_order = chosen && chosen->first == 'a' && chosen->second == "bc" &&
        calls == std::vector<int>{2, 1};

    calls.clear();
    auto const sequenced = sequence(callback, first, first, last)("abcd");
    bool const sequenced_in_order = sequenced && sequenced->first == 1 && sequenced->second == "d" &&
        calls == std::vector<int>{1, 1, 3, 4};

    int applications = 0;
    auto early = [&applications](auto...){ ++applications; return 1; };
    bool const applied_early = !sequence(early, item, empty<char>)("ab") && applications == 1;

    applications = 0;
    auto zero = [&applications]{ ++applications; return 1; };
    auto const empty_pack = sequence(zero)("abc");
    bool const empty_unchanged = empty_pack && empty_pack->second == "abc" && applications == 0;

    auto skipped = skip(str("prefix"), StatefulParser{});
    bool const independent_copies = skipped("prefixfallback")->first == 1 &&
        skipped("prefixfallback")->first == 2;
    auto fresh = satisfy(FreshPredicate{});
    bool const predicate_copies = fresh("a") && fresh("a");
    bool const token_copies = token(copied_value)("")->first.generation ==
        reference_token(copied_value)("")->first.generation;
    bool wrapper_results = true;
    for (auto input : {"", "ab", " ab ", "\r\nab\txyz", "ac", "  ac"}) {
        wrapper_results = wrapper_results && token(str("ab"))(input) == reference_token(str("ab"))(input) &&
            token(str(" ab"))(input) == reference_token(str(" ab"))(input);
    }
    int token_calls = 0;
    auto const token_failure = token([&token_calls](std::string_view) -> Parsed_t<char>
    {
        ++token_calls;
        return {};
    })("  missing");
    bool const token_once = !token_failure && token_calls == 1 && !token(str(" ab"))(" ab ");

    calls.clear();
    auto const absent = maybe(failed)("abc");
    bool const optional_failure = absent && !absent->first && absent->second == "abc" &&
        calls == std::vector<int>{2};
    auto optional = maybe(StatefulParser{});
    auto const first_optional = optional("prefix");
    auto const second_optional = optional("prefix");
    bool const optional_copies = first_optional && second_optional &&
        first_optional->first == 1 && second_optional->first == 1;

    if (failed_in_order && chose_in_order && sequenced_in_order && applied_early && empty_unchanged &&
        independent_copies && predicate_copies && token_copies && wrapper_results && token_once &&
        optional_failure && optional_copies) {
        return 0;
    } else {
        std::cerr << "Parser ordering, copying, remainder, or empty-pack regression\n";
        return 1;
    }
}
