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

#include <optional>
#include <memory>
#include <limits>
#include <cstdint>
#include <cmath>
#include <charconv>
#include <algorithm>
#include <array>
#include <stdexcept>

#include "eop_ast.h"

using std::pair;
using std::string;
using std::string_view;
using std::vector;

string json_object(string const& str)
{
    return '{' + str + '}';
}

string json_object(string const& name, string const& value)
{
    return "{\"" + name + "\":" + value + '}';
}

string json_member(string const& name, string const& value)
{
    return '"' + name + "\":" + value;
}

string json_string(string const& str)
{
    return '"' + str + '"';
}

string json_eop(string const& type, string const& value)
{
    return "{\"type\":\"" + type + "\",\"value\":" + value + "}";
}

string fmt(Eop const& x)
{
    return x.self_->fmt_();
}

string json(Eop const& x)
{
    return x.self_->json_();
}

Eop prune(Eop const& x, Eval& eval)
{
    eval = {};
    return x.self_->prune_(eval);
}

struct Pruning
{
    template <typename T>
    static T const* get(Eop const& node)
    {
        auto const* model = dynamic_cast<Eop::Model<T> const*>(node.self_.get());
        return model ? &model->data_ : nullptr;
    }

    static bool has_label(Eop const& node)
    {
        if (auto const* statement = get<Statement>(node)) {
            return statement->label.has_value() || has_label(statement->value);
        } else if (auto const* control = get<Control_statement>(node)) {
            return has_label(control->value);
        } else if (auto const* body = get<Body>(node)) {
            return has_label(body->value);
        } else if (auto const* conditional = get<Conditional>(node)) {
            return has_label(conditional->true_statement) ||
                (conditional->false_statement && has_label(*conditional->false_statement));
        } else if (auto const* loop = get<While>(node)) {
            return has_label(loop->statement);
        } else if (auto const* do_loop = get<Do>(node)) {
            return has_label(do_loop->statement);
        } else if (auto const* compound = get<Compound>(node)) {
            return has_label(compound->value);
        } else if (auto const* switch_statement = get<Switch>(node)) {
            return has_label(switch_statement->cases);
        } else if (auto const* case_statement = get<Case>(node)) {
            return has_label(case_statement->statements);
        } else if (auto const* optional = get<std::optional<Eop>>(node)) {
            return *optional && has_label(**optional);
        } else {
            return false;
        }
    }

    static bool has_label(vector<Eop> const& nodes)
    {
        return std::ranges::any_of(nodes, [](auto const& node){ return has_label(node); });
    }

    static bool needs_scope(Eop const& node)
    {
        if (auto const* x = get<Statement>(node)) {
            return needs_scope(x->value);
        } else {
            return get<Construction>(node) || get<Typedef>(node) || get<Conditional>(node) ||
                get<While>(node) || get<Do>(node);
        }
    }
};

namespace {

Eop required_statement(Eop const& value)
{
    return fmt(value).empty() ? Eop{Compound{{}}} : value;
}

Eop selected_statement(Eop const& value)
{
    if (Pruning::needs_scope(value)) {
        return Eop{Compound{{value}}};
    } else {
        return value;
    }
}

bool exact_real(double value)
{
    if (!std::isfinite(value)) {
        return false;
    } else {
        string const text = fmt(Real{value});
        double parsed{};
        auto const result = std::from_chars(text.data(), text.data() + text.size(), parsed);
        return result.ec == std::errc{} && result.ptr == text.data() + text.size() &&
            parsed == value && std::signbit(parsed) == std::signbit(value);
    }
}

std::optional<double> numeric_value(Eval const& eval)
{
    if (eval.boolean_literal) {
        return *eval.boolean_literal ? 1.0 : 0.0;
    } else if (eval.integer_literal) {
        return *eval.integer_literal;
    } else {
        return eval.real_literal;
    }
}

template <typename Op>
std::optional<Eop> fold_binary(Op op, Eval const& left, Eval const& right, Eval& result)
{
    result = {};
    if constexpr (std::same_as<Op, Equality::Type> || std::same_as<Op, Relational::Type>) {
        auto const a = numeric_value(left);
        auto const b = numeric_value(right);
        if (a && b && std::isfinite(*a) && std::isfinite(*b)) {
            if constexpr (std::same_as<Op, Equality::Type>) {
                result.boolean_literal = op == Equality::Type::eq_v ? *a == *b : *a != *b;
            } else {
                switch (op) {
                    case Relational::Type::lt_v: result.boolean_literal = *a < *b; break;
                    case Relational::Type::gt_v: result.boolean_literal = *a > *b; break;
                    case Relational::Type::le_v: result.boolean_literal = *a <= *b; break;
                    case Relational::Type::ge_v: result.boolean_literal = *a >= *b; break;
                }
            }
            return Eop{Boolean{*result.boolean_literal}};
        } else {
            return {};
        }
    } else {
        if (left.integer_literal && right.integer_literal) {
            std::int64_t const a = *left.integer_literal;
            std::int64_t const b = *right.integer_literal;
            std::optional<std::int64_t> value;
            if constexpr (std::same_as<Op, Additive::Type>) {
                value = op == Additive::Type::plus_v ? a + b : a - b;
            } else {
                if (op == Multiplicative::Type::mul_v) {
                    value = a * b;
                } else if (b != 0 && !(a == std::numeric_limits<int>::min() && b == -1)) {
                    value = op == Multiplicative::Type::quot_v ? a / b : a % b;
                }
            }
            // INT_MIN's positive magnitude is not an accepted integer token.
            if (value && *value > std::numeric_limits<int>::min() && *value <= std::numeric_limits<int>::max()) {
                result.integer_literal = static_cast<int>(*value);
                return Eop{Integer{*result.integer_literal}};
            } else {
                return {};
            }
        } else if ((left.integer_literal || left.real_literal) && (right.integer_literal || right.real_literal)) {
            double const a = *numeric_value(left);
            double const b = *numeric_value(right);
            std::optional<double> value;
            if constexpr (std::same_as<Op, Additive::Type>) {
                value = op == Additive::Type::plus_v ? a + b : a - b;
            } else {
                if (op == Multiplicative::Type::mul_v) {
                    value = a * b;
                } else if (op == Multiplicative::Type::quot_v && b != 0.0) {
                    value = a / b;
                }
            }
            if (value && exact_real(*value)) {
                result.real_literal = *value;
                return Eop{Real{*value}};
            } else {
                return {};
            }
        } else {
            return {};
        }
    }
}

template <typename Node, typename Op>
Eop prune_binary(Eop const& first, vector<pair<Op, Eop>> const& rest, Eval& eval)
{
    Eval accumulated;
    Eop head = prune(first, accumulated);
    vector<pair<Op, Eop>> tail;
    tail.reserve(rest.size());
    for (auto const& [op, operand] : rest) {
        Eval current;
        Eop value = prune(operand, current);
        Eval folded;
        if (auto const result = tail.empty() ? fold_binary(op, accumulated, current, folded) : std::optional<Eop>{}) {
            head = *result;
            accumulated = folded;
        } else {
            tail.emplace_back(op, value);
            accumulated = {};
        }
    }
    if (tail.empty()) {
        eval = accumulated;
        return head;
    } else {
        eval = {};
        return Eop{Node{head, tail}};
    }
}

template <typename Node>
Eop prune_logical(Eop const& first, vector<Eop> const& rest, bool conjunction, Eval& eval)
{
    vector<Eop> operands;
    bool stopped = false;
    auto append = [&](Eop const& operand)
    {
        if (!stopped) {
            Eval current;
            Eop value = prune(operand, current);
            if (operands.empty() && current.boolean_literal) {
                if (*current.boolean_literal != conjunction) {
                    operands.emplace_back(Eop{Boolean{*current.boolean_literal}});
                    eval = current;
                    stopped = true;
                }
            } else {
                operands.emplace_back(value);
                eval = {};
            }
        }
    };
    append(first);
    for (auto const& operand : rest) {
        append(operand);
    }
    if (operands.empty()) {
        eval = {};
        eval.boolean_literal = conjunction;
        return Eop{Boolean{conjunction}};
    } else if (operands.size() == 1) {
        return operands.front();
    } else {
        Eop head = operands.front();
        operands.erase(operands.begin());
        return Eop{Node{head, operands}};
    }
}

}

string fmt(Identifier const& x)
{
    return x.value;
}

string json(Identifier const& x)
{
    return json_eop("identifier", json_string(fmt(x)));
}

Eop prune(Identifier const& x, Eval&)
{
    return Eop{x};
}

string fmt(Literal const& x)
{
    return fmt(x.value);
}

string json(Literal const& x)
{
    return json_eop("literal", json(x.value));
}

Eop prune(Literal const& x, Eval& eval)
{
    auto node{prune(x.value, eval)};
    if (eval.boolean_literal) {
        return Eop{Boolean{*eval.boolean_literal}};
    } else if (eval.integer_literal) {
        return Eop{Integer{*eval.integer_literal}};
    } else if (eval.real_literal) {
        return Eop{Real{*eval.real_literal}};
    } else {
        return node;
    }
}

string fmt(Boolean const& x)
{
    return (x.value ? "true" : "false");
}

string json(Boolean const& x)
{
    return json_eop("boolean", fmt(x));
}

Eop prune(Boolean const& x, Eval& eval)
{
    eval.boolean_literal = x.value;
    return Eop{x};
}

string fmt(Integer const& x)
{
    return std::to_string(x.value);
}

string json(Integer const& x)
{
    return json_eop("integer", fmt(x));
}

Eop prune(Integer const& x, Eval& eval)
{
    eval.integer_literal = x.value;
    return Eop{x};
}

string fmt(Real const& x)
{
    if (!std::isfinite(x.value)) {
        throw std::domain_error("Cannot format a non-finite real");
    } else {
        std::array<char, 512> buffer;
        auto const result = std::to_chars(buffer.data(), buffer.data() + buffer.size(),
            x.value, std::chars_format::fixed);
        if (result.ec != std::errc{}) {
            throw std::runtime_error("Real formatting failed");
        } else {
            string const text(buffer.data(), result.ptr);
            return text.find('.') == string::npos ? text + ".0" : text;
        }
    }
}

string json(Real const& x)
{
    return json_eop("real", fmt(x));
}

Eop prune(Real const& x, Eval& eval)
{
    eval.real_literal = x.value;
    return Eop{x};
}

string fmt(Comment const& x)
{
    return "// " + x.value + '\n';
}

string json(Comment const& x)
{
    return json_eop("comment", json_string(fmt(x)));
}

Eop prune(Comment const& x, Eval&)
{
    return Eop{x};
}

string fmt(Basic_type const& x)
{
    switch (x.value) {
        case Basic_type::Type::bool_v:
            return "bool";
        case Basic_type::Type::int_v:
            return "int";
        case Basic_type::Type::double_v:
            return "double";
    }
}

string json(Basic_type const& x)
{
    return json_eop("basic_type", json_string(fmt(x)));
}

Eop prune(Basic_type const& x, Eval&)
{
    return Eop{x};
}

string fmt(Expression const& x)
{
    return to_csv(x.conjunction, x.conjunctions, " || ", fmt_formatter);
}

string json(Expression const& x)
{
    return json_eop("expression", json_array(x.conjunction, x.conjunctions));
}

Eop prune(Expression const& x, Eval& eval)
{
    if (x.conjunctions.empty()) {
        return prune(x.conjunction, eval);
    } else {
        return prune_logical<Expression>(x.conjunction, x.conjunctions, false, eval);
    }
}

string fmt(Conjunction const& x)
{
    return to_csv(x.equality, x.equalities, " && ", fmt_formatter);
}

string json(Conjunction const& x)
{
    return json_eop("conjunction", json_array(x.equality, x.equalities));
}

Eop prune(Conjunction const& x, Eval& eval)
{
    if (x.equalities.empty()) {
        return prune(x.equality, eval);
    } else {
        return prune_logical<Conjunction>(x.equality, x.equalities, true, eval);
    }
}

string fmt(Equality const& x)
{
    return to_csv(x.relational, x.relationals, Equality::separator, fmt_formatter);
}

string json(Equality const& x)
{
    return json_eop("equality", json_array(x.relational, x.relationals, Equality::json_formatter));
}

Eop prune(Equality const& x, Eval& eval)
{
    return prune_binary<Equality>(x.relational, x.relationals, eval);
}

string fmt(Relational const& x)
{
    return to_csv(x.additive, x.additives, Relational::separator, fmt_formatter);
}

string json(Relational const& x)
{
    return json_eop("relational", json_array(x.additive, x.additives, Relational::json_formatter));
}

Eop prune(Relational const& x, Eval& eval)
{
    return prune_binary<Relational>(x.additive, x.additives, eval);
}

string fmt(Additive const& x)
{
    return to_csv(x.multiplicative, x.multiplicatives, Additive::separator, fmt_formatter);
}

string json(Additive const& x)
{
    return json_eop("additive", json_array(x.multiplicative, x.multiplicatives, Additive::json_formatter));
}

Eop prune(Additive const& x, Eval& eval)
{
    return prune_binary<Additive>(x.multiplicative, x.multiplicatives, eval);
}

string fmt(Multiplicative const& x)
{
    return to_csv(x.prefix, x.prefixes, Multiplicative::separator, fmt_formatter);
}

string json(Multiplicative const& x)
{
    return json_eop("multiplicative", json_array(x.prefix, x.prefixes, Multiplicative::json_formatter));
}

Eop prune(Multiplicative const& x, Eval& eval)
{
    return prune_binary<Multiplicative>(x.prefix, x.prefixes, eval);
}

string fmt(Prefix const& x)
{
    switch (x.value.first) {
        case Prefix::Type::neg_v:
            return '-' + fmt(x.value.second);
        case Prefix::Type::not_v:
            return '!' + fmt(x.value.second);
        case Prefix::Type::const_v:
            return "const " + fmt(x.value.second);
        case Prefix::Type::none_v:
            return fmt(x.value.second);
    }
}

string json(Prefix const& x)
{
    switch (x.value.first) {
        case Prefix::Type::neg_v:
            return json_eop(
                "prefix",
                json_object(
                    json_member("type", json_string("-")) + ',' +
                    json_member("value", json(x.value.second))
                )
            );
        case Prefix::Type::not_v:
            return json_eop(
                "prefix",
                json_object(
                    json_member("type", json_string("!")) + ',' +
                    json_member("value", json(x.value.second))
                )
            );
        case Prefix::Type::const_v:
            return json_eop(
                "prefix",
                json_object(
                    json_member("type", json_string("const")) + ',' +
                    json_member("value", json(x.value.second))
                )
            );
        case Prefix::Type::none_v:
            return json_eop(
                "prefix",
                json_object(
                    json_member("type", "null") + ',' +
                    json_member("value", json(x.value.second))
                )
            );
    }
}

Eop prune(Prefix const& x, Eval& eval)
{
    Eval operand_eval;
    Eop operand = prune(x.value.second, operand_eval);
    if (x.value.first == Prefix::Type::none_v) {
        eval = operand_eval;
        return operand;
    } else if (x.value.first == Prefix::Type::not_v && operand_eval.boolean_literal) {
        eval.boolean_literal = !*operand_eval.boolean_literal;
        return Eop{Boolean{*eval.boolean_literal}};
    } else if (x.value.first == Prefix::Type::neg_v && operand_eval.integer_literal &&
               *operand_eval.integer_literal != std::numeric_limits<int>::min()) {
        eval.integer_literal = -*operand_eval.integer_literal;
        return Eop{Integer{*eval.integer_literal}};
    } else if (x.value.first == Prefix::Type::neg_v && operand_eval.real_literal &&
               exact_real(-*operand_eval.real_literal)) {
        eval.real_literal = -*operand_eval.real_literal;
        return Eop{Real{*eval.real_literal}};
    } else {
        eval = {};
        return Eop{Prefix{pair{x.value.first, operand}}};
    }
}

string fmt(Ref const&)
{
    return "&";
}

string json(Ref const&)
{
    return json_eop("ref", "null");
}

Eop prune(Ref const& x, Eval&)
{
    return Eop{x};
}

string fmt(Postfix const& x)
{
    string ret{fmt(x.primary)};
    for (auto const& post : x.post) {
        switch (post.first) {
            case Postfix::Type::id_v:
                ret += "." + fmt(post.second);
                break;
            case Postfix::Type::exprs_v:
                ret += "(" + fmt(post.second) + ")";
                break;
            case Postfix::Type::index_v:
                ret += '[' + fmt(post.second) + ']';
                break;
            case Postfix::Type::ref_v:
                ret += '&';
                break;
        }
    }
    return ret;
}

string json(Postfix const& x)
{
    return json_eop(
        "postfix",
        json_object(
            json_member("primary", json(x.primary)) + ',' +
            json_member("post", x.postfix_json())
        )
    );
}

Eop prune(Postfix const& x, Eval& eval)
{
    Eval primary_eval{eval};
    Eop const value{prune(x.primary, primary_eval)};
    Eop primary = primary_eval.integer_literal && !x.post.empty() && x.post.front().first == Postfix::Type::id_v
        ? Eop{Primary{value, true}} : value;

    if (x.post.empty()) {
        eval = primary_eval;
        return primary;
    } else {
        vector<pair<Postfix::Type, Eop>> posts;
        posts.reserve(x.post.size());

        Eval post_eval{eval};
        for (auto const& p : x.post)
        {
            Eop post{prune(p.second, post_eval)};
            posts.emplace_back(pair{p.first, post});
        }

        return Eop{Postfix{primary, posts}};
    }
}

string fmt(Typename const&)
{
    return "typename";
}

string json(Typename const&)
{
    return json_eop("typename", "null");
}

Eop prune(Typename const& x, Eval&)
{
    return Eop{x};
}

string fmt(Primary const& x)
{
    return (x.is_expression ? '(' + fmt(x.value) + ')' : fmt(x.value));
}

string json(Primary const& x)
{
    return json_eop("primary", json(x.value));
}

Eop prune(Primary const& x, Eval& eval)
{
    Eop value = prune(x.value, eval);
    string const text = fmt(value);
    if (x.is_expression && ((!eval.boolean_literal && !eval.integer_literal && !eval.real_literal &&
                            !Pruning::get<Identifier>(value)) || text.starts_with('-'))) {
        return Eop{Primary{value, true}};
    } else {
        return value;
    }
}

string fmt(Expression_list const& x)
{
    return to_csv(x.expression, x.expressions, ", ", fmt_formatter);
}

string json(Expression_list const& x)
{
    return json_eop("expression_list", json_array(x.expression, x.expressions));
}

Eop prune(Expression_list const& x, Eval& eval)
{
    Eval expression_eval{eval};
    return Eop{Expression_list{prune(x.expression, expression_eval), prune(x.expressions, eval)}};
}

string fmt(Enumeration const& x)
{
    return "enum " + fmt(x.name) + "{" + fmt(x.values) + "};";
}

string json(Enumeration const& x)
{
    return json_eop(
        "enumeration",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("values", json(x.values))
        )
    );
}

Eop prune(Enumeration const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval values_eval{eval};
    Eop values{prune(x.values, values_eval)};

    return Eop{Enumeration{name, values}};
}

string fmt(Identifier_list const& x)
{
    return to_csv(x.identifier, x.identifiers, ", ", fmt_formatter);
}

string json(Identifier_list const& x)
{
    return json_eop("identifier_list", json_array(x.identifier, x.identifiers));
}

Eop prune(Identifier_list const& x, Eval& eval)
{
    Eval identifier_eval{eval};
    return Eop{Identifier_list{prune(x.identifier, identifier_eval), prune(x.identifiers, eval)}};
}

string fmt(Structure const& x)
{
    return "struct " + fmt(x.name) + fmt(x.body) + ';';
}

string json(Structure const& x)
{
    return json_eop(
        "structure",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Structure const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval body_eval{eval};
    std::optional<Eop> body;
    if (x.body) body = prune(*x.body, body_eval);

    return Eop{Structure{name, body}};
}

string fmt(Structure_name const& x)
{
    return fmt(x.value);
}

string json(Structure_name const& x)
{
    return json_eop("structure_name", json(x.value));
}

Eop prune(Structure_name const& x, Eval& eval)
{
    return prune(x.value, eval);
}

string fmt(Structure_body const& x)
{
    return '{' + to_csv(x.value, " ", fmt_formatter) + '}';
}

string json(Structure_body const& x)
{
    return json_eop("structure_body", json_array(x.value));
}

Eop prune(Structure_body const& x, Eval& eval)
{
    return Eop{Structure_body{prune(x.value, eval)}};
}

string fmt(Member const& x)
{
    return fmt(x.value);
}

string json(Member const& x)
{
    return json_eop("member", json(x.value));
}

Eop prune(Member const& x, Eval& eval)
{
    return prune(x.value, eval);
}

string fmt(Data_member const& x)
{
    return fmt(x.type) + ' ' + fmt(x.name) + (x.index ? '[' + fmt(x.index) + ']' : "") + ';';
}

string json(Data_member const& x)
{
    return json_eop(
        "data_member",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("name", json(x.name)) + ',' +
            json_member("index", json(x.index))
        )
    );
}

Eop prune(Data_member const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eop type{prune(x.type, type_eval)};

    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval index_eval;
    std::optional<Eop> index;
    if (x.index) index = prune(*x.index, index_eval);

    return Eop{Data_member{type, name, index}};
}

string fmt(Constructor const& x)
{
    return
        fmt(x.name) + '(' +
        fmt(x.parameters) + ')' +
        (x.initializers ? ": " + fmt(x.initializers) : "") +
        fmt(x.body);
}

string json(Constructor const& x)
{
    return json_eop(
        "constructor",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("parameters", json(x.parameters)) + ',' +
            json_member("initializers", json(x.initializers)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Constructor const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval parameters_eval{eval};
    std::optional<Eop> parameters;
    if (x.parameters) parameters = prune(*x.parameters, parameters_eval);

    Eval initializers_eval{eval};
    std::optional<Eop> initializers;
    if (x.initializers) initializers = prune(*x.initializers, initializers_eval);

    Eval body_eval{eval};
    Eop body{prune(x.body, body_eval)};

    return Eop{Constructor{name, parameters, initializers, body}};
}

string fmt(Destructor const& x)
{
    return '~' + fmt(x.name) + "()" + fmt(x.body);
}

string json(Destructor const& x)
{
    return json_eop(
        "destructor",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Destructor const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval body_eval{eval};
    Eop body{prune(x.body, body_eval)};

    return Eop{Destructor{name, body}};
}

string fmt(Assign const& x)
{
    return "void operator=(" + fmt(x.parameter) + ')' + fmt(x.body);
}

string json(Assign const& x)
{
    return json_eop(
        "assign",
        json_object(
            json_member("parameter", json(x.parameter)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Assign const& x, Eval& eval)
{
    Eval parameter_eval{eval};
    Eop parameter{prune(x.parameter, parameter_eval)};

    Eval body_eval{eval};
    Eop body{prune(x.body, body_eval)};

    return Eop{Assign{parameter, body}};
}

string fmt(Apply const& x)
{
    return (x.type ? fmt(x.type) : "void") + " operator()(" + fmt(x.parameters) + ')' + fmt(x.body);
}

string json(Apply const& x)
{
    return json_eop(
        "apply",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("parameters", json(x.parameters)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Apply const& x, Eval& eval)
{
    Eval type_eval{eval};
    std::optional<Eop> type;
    if (x.type) type = prune(*x.type, type_eval);

    Eval parameters_eval{eval};
    std::optional<Eop> parameters;
    if (x.parameters) parameters = prune(*x.parameters, parameters_eval);

    Eval body_eval{eval};
    Eop body{prune(x.body, body_eval)};

    return Eop{Apply{type, parameters, body}};
}

string fmt(Index const& x)
{
    return fmt(x.type) + " operator[](" + fmt(x.parameter) + ')' + fmt(x.body);
}

string json(Index const& x)
{
    return json_eop(
        "index",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("parameter", json(x.parameter)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Index const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eop type{prune(x.type, type_eval)};

    Eval parameter_eval{eval};
    Eop parameter{prune(x.parameter, parameter_eval)};

    Eval body_eval{eval};
    Eop body{prune(x.body, body_eval)};

    return Eop{Index{type, parameter, body}};
}

string fmt(Initializer_list const& x)
{
    return to_csv(x.initializer, x.initializers, ", ", fmt_formatter);
}

string json(Initializer_list const& x)
{
    return json_eop("initializer_list", json_array(x.initializer, x.initializers));
}

Eop prune(Initializer_list const& x, Eval& eval)
{
    Eval initializer_eval;
    return Eop{Initializer_list{prune(x.initializer, initializer_eval), prune(x.initializers, eval)}};
}

string fmt(Initializer const& x)
{
    return fmt(x.name) + '(' + fmt(x.arguments) + ')';
}

string json(Initializer const& x)
{
    return json_eop(
        "initializer",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("arguments", json(x.arguments))
        )
    );
}

Eop prune(Initializer const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval arguments_eval;
    std::optional<Eop> arguments;
    if (x.arguments) arguments = prune(*x.arguments, arguments_eval);

    return Eop{Initializer{name, arguments}};
}

string fmt(Typedef const& x)
{
    return "typedef " + fmt(x.type) + ' ' + fmt(x.name) + ';';
}

string json(Typedef const& x)
{
    return json_eop(
        "typedef",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("name", json(x.name))
        )
    );
}

Eop prune(Typedef const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eop type{prune(x.type, type_eval)};

    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    return Eop{Typedef{type, name}};
}

string fmt(Procedure const& x)
{
    return
        (x.type ? fmt(x.type) : "void") + ' ' +
        fmt(x.name) + '(' +
        fmt(x.parameters) + ')' +
        (x.body ? fmt(x.body) : ";");
}

string json(Procedure const& x)
{
    return json_eop(
        "procedure",
        json_object(
            json_member("type", (x.type ? json_string(fmt(x.type)) : "null")) + ',' +
            json_member("name", json(x.name)) + ',' +
            json_member("parameters", (x.parameters ? json(x.parameters) : "null")) + ',' +
            json_member("body", (x.body ? json(x.body) : "null"))
        )
    );
}

Eop prune(Procedure const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eval name_eval{eval};
    Eval parameters_eval{eval};
    Eval body_eval{eval};

    return Eop{
        Procedure{
            x.type ? prune(x.type, type_eval) : x.type,
            prune(x.name, name_eval),
            x.parameters ? std::optional<Eop>{prune(*x.parameters, parameters_eval)} : std::optional<Eop>{},
            x.body ? std::optional<Eop>{prune(*x.body, body_eval)} : std::optional<Eop>{}
        }
    };
}

string fmt(Procedure_name const& x)
{
    return fmt(x.value);
}

string json(Procedure_name const& x)
{
    return json_eop("procedure_name", json(x.value));
}

Eop prune(Procedure_name const& x, Eval& eval)
{
    return prune(x.value, eval);
}

string fmt(Operator const& x)
{
    switch (x.value) {
        case Operator::Type::eq_v: return "operator==";
        case Operator::Type::lt_v: return "operator<";
        case Operator::Type::plus_v: return "operator+";
        case Operator::Type::minus_v: return "operator-";
        case Operator::Type::mul_v: return "operator*";
        case Operator::Type::quot_v: return "operator/";
        case Operator::Type::rem_v: return "operator%";
    }
}

string json(Operator const& x)
{
    return json_eop("operator", json_string(fmt(x)));
}

Eop prune(Operator const& x, Eval&)
{
    return Eop{x};
}

string fmt(Parameter_list const& x)
{
    return to_csv(x.parameter, x.parameters, ", ", fmt_formatter);
}

string json(Parameter_list const& x)
{
    return json_eop("parameter_list", json_array(x.parameter, x.parameters));
}

Eop prune(Parameter_list const& x, Eval& eval)
{
    Eval parameter_eval;
    return Eop{Parameter_list{prune(x.parameter, parameter_eval), prune(x.parameters, eval)}};
}

string fmt(Parameter const& x)
{
    return fmt(x.type) + ' ' + fmt(x.name);
}

string json(Parameter const& x)
{
    return json_eop(
        "parameter",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("name", json(x.name))
        )
    );
}

Eop prune(Parameter const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eop type{prune(x.type, type_eval)};

    Eval name_eval{eval};
    std::optional<Eop> name;
    if (x.name) name = prune(*x.name, name_eval);

    return Eop{Parameter{type, name}};
}

string fmt(Body const& x)
{
    return fmt(x.value);
}

string json(Body const& x)
{
    return json_eop("body", json(x.value));
}

Eop prune(Body const& x, Eval& eval)
{
    return prune(x.value, eval);
}

string fmt(Statement const& x)
{
    return (x.label ? fmt(x.label) + ": " : "") + fmt(x.value);
}

string json(Statement const& x)
{
    return json_eop(
        "statement",
        json_object(
            json_member("label", json(x.label)) + ',' +
            json_member("value", json(x.value))
        )
    );
}

Eop prune(Statement const& x, Eval& eval)
{
    Eop value = prune(x.value, eval);
    if (x.label) {
        return Eop{Statement{x.label, required_statement(value)}};
    } else {
        return value;
    }
}

string fmt(Simple_statement const& x)
{
    return fmt(x.value) + ';';
}

string json(Simple_statement const& x)
{
    return json_eop("simple_statement", json(x.value));
}

Eop prune(Simple_statement const& x, Eval& eval)
{
    return Eop{Simple_statement{prune(x.value, eval)}};
}

string fmt(Assignment const& x)
{
    return fmt(x.lvalue) + " = " + fmt(x.rvalue) + ';';
}

string json(Assignment const& x)
{
    return json_eop(
        "assignment",
        json_object(
            json_member("lvalue", json(x.lvalue)) + ',' +
            json_member("rvalue", json(x.rvalue))
        )
    );
}

Eop prune(Assignment const& x, Eval& eval)
{
    Eval lvalue_eval{eval};
    Eop lvalue{prune(x.lvalue, lvalue_eval)};

    Eval rvalue_eval{eval};
    Eop rvalue{prune(x.rvalue, rvalue_eval)};

    return Eop{Assignment{lvalue, rvalue}};
}

string fmt(Construction const& x)
{
    return fmt(x.type) + ' ' + fmt(x.name) + fmt(x.initialization) + ';';
}

string json(Construction const& x)
{
    return json_eop(
        "construction",
        json_object(
            json_member("type", json(x.type)) + ',' +
            json_member("name", json(x.name)) + ',' +
            json_member("initialization", json(x.initialization))
        )
    );
}

Eop prune(Construction const& x, Eval& eval)
{
    Eval type_eval{eval};
    Eop type{prune(x.type, type_eval)};

    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval initialization_eval{eval};
    std::optional<Eop> initialization;
    if (x.initialization) initialization = prune(*x.initialization, initialization_eval);

    return Eop{Construction{type, name, initialization}};
}

string fmt(Control_statement const& x)
{
    return fmt(x.value);
}

string json(Control_statement const& x)
{
    return json_eop("control_statement", json(x.value));
}

Eop prune(Control_statement const& x, Eval& eval)
{
    return prune(x.value, eval);
}

string fmt(Initialization const& x)
{
    return x.expressions ? '(' + fmt(x.expressions) + ')' : " = " + fmt(x.expression);
}

string json(Initialization const& x)
{
    return json_eop("initialization", x.expressions ? json(x.expressions) : json(x.expression));
}

Eop prune(Initialization const& x, Eval& eval)
{
    if (x.expressions) {
        return Eop{Initialization{prune(*x.expressions, eval), {}}};
    } else {
        return Eop{Initialization{{}, prune(*x.expression, eval)}};
    }
}

string fmt(Return const& x)
{
    return "return" + (x.value ? ' ' + fmt(x.value) : "") + ';';
}

string json(Return const& x)
{
    return json_eop("return", json(x.value));
}

Eop prune(Return const& x, Eval& eval)
{
    if (x.value) {
        return Eop{Return{prune(*x.value, eval)}};
    } else {
        return Eop{x};
    }
}

string fmt(Conditional const& x)
{
    return
        "if (" + fmt(x.condition) + ") " +
        fmt(x.true_statement) +
        (x.false_statement ? " else " + fmt(x.false_statement) : "");
}

string json(Conditional const& x)
{
    return json_eop(
        "conditional",
        json_object(
            json_member("condition", json(x.condition)) + ',' +
            json_member("true", json(x.true_statement)) + ',' +
            json_member("false", json(x.false_statement))
        )
    );
}

Eop prune(Conditional const& x, Eval&)
{
    Eval condition_eval;
    Eval true_eval;
    Eval false_eval;
    Eop condition = prune(x.condition, condition_eval);
    auto const constant = numeric_value(condition_eval);
    bool const drops_label = constant && (*constant != 0.0 ?
        x.false_statement && Pruning::has_label(*x.false_statement) : Pruning::has_label(x.true_statement));
    if (constant && std::isfinite(*constant) && !drops_label) {
        if (*constant != 0.0) {
            return selected_statement(prune(x.true_statement, true_eval));
        } else if (x.false_statement) {
            return selected_statement(prune(*x.false_statement, false_eval));
        } else {
            return Eop{std::optional<Eop>{}};
        }
    } else {
        return Eop{Conditional{
            condition,
            required_statement(prune(x.true_statement, true_eval)),
            x.false_statement ? std::optional<Eop>{required_statement(prune(*x.false_statement, false_eval))} :
                std::optional<Eop>{}
        }};
    }
}

string fmt(Switch const& x)
{
    return "switch (" + fmt(x.conditional) + ") {" + to_csv(x.cases, " ", fmt_formatter) + '}';

}

string json(Switch const& x)
{
    return json_eop(
        "switch",
        json_object(
            json_member("conditional", json(x.conditional)) + ',' +
            json_member("cases", json_array(x.cases))
        )
    );
}

Eop prune(Switch const& x, Eval& eval)
{
    Eval conditional_eval{eval};
    Eop conditional{prune(x.conditional, conditional_eval)};

    // NOTE: Could further prune conditionals that evaluate to an integer or bool literal here
    vector cases{prune(x.cases, eval)};

    return Eop{Switch{conditional, cases}};
}

string fmt(Case const& x)
{
    return "case " + fmt(x.condition) + ": " + to_csv(x.statements, " ", fmt_formatter);
}

string json(Case const& x)
{
    return json_eop(
        "case",
        json_object(
            json_member("condition", json(x.condition)) + ',' +
            json_member("statement", json_array(x.statements))
        )
    );
}

Eop prune(Case const& x, Eval& eval)
{
    Eval condition_eval{eval};
    Eop condition{prune(x.condition, condition_eval)};

    vector statements{prune(x.statements, eval)};

    return Eop{Case{condition, statements}};
}

string fmt(While const& x)
{
    return "while (" + fmt(x.condition) + ") " + fmt(x.statement);
}

string json(While const& x)
{
    return json_eop(
        "while",
        json_object(
            json_member("condition", json(x.condition)) + ',' +
            json_member("statement", json(x.statement))
        )
    );
}

Eop prune(While const& x, Eval&)
{
    Eval condition_eval;
    Eval statement_eval;
    Eop condition = prune(x.condition, condition_eval);
    auto const constant = numeric_value(condition_eval);
    if (constant && *constant == 0.0 && !Pruning::has_label(x.statement)) {
        return Eop{std::optional<Eop>{}};
    } else {
        return Eop{While{condition, required_statement(prune(x.statement, statement_eval))}};
    }
}

string fmt(Do const& x)
{
    return "do " + fmt(x.statement) + " while (" + fmt(x.condition) + ");";
}

string json(Do const& x)
{
    return json_eop(
        "do",
        json_object(
            json_member("condition", json(x.condition)) + ',' +
            json_member("statement", json(x.statement))
        )
    );
}

Eop prune(Do const& x, Eval& eval)
{
    Eval condition_eval{eval};
    Eop condition{prune(x.condition, condition_eval)};

    Eval statement_eval{eval};
    return Eop{Do{condition, required_statement(prune(x.statement, statement_eval))}};
}

string fmt(Compound const& x)
{
    return '{' + to_csv(x.value, " ", fmt_formatter) + '}';
}

string json(Compound const& x)
{
    return json_eop("compound", json_array(x.value));
}

Eop prune(Compound const& x, Eval& eval)
{
    return Eop{Compound{prune(x.value, eval)}};
}

string fmt(Break const&)
{
    return "break;";
}

string json(Break const&)
{
    return json_eop("break", "null");
}

Eop prune(Break const& x, Eval&)
{
    return Eop{x};
}

string fmt(Goto const& x)
{
    return "goto " + fmt(x.value) + ';';
}

string json(Goto const& x)
{
    return json_eop("goto", json(x.value));
}

Eop prune(Goto const& x, Eval&)
{
    return Eop{x};
}

string fmt(Template const& x)
{
    return fmt(x.declaration) + ' ' + fmt(x.definition);
}

string json(Template const& x)
{
    return json_eop(
        "template",
        json_object(
            json_member("declaration", json(x.declaration)) + ',' +
            json_member("definition", json(x.definition))
        )
    );
}

Eop prune(Template const& x, Eval& eval)
{
    Eval declaration_eval{eval};
    Eop declaration{prune(x.declaration, declaration_eval)};

    Eval definition_eval{eval};
    Eop definition{prune(x.definition, definition_eval)};

    return Eop{Template{declaration, definition}};
}

string fmt(Specialization const& x)
{
    return
        "struct " +
        fmt(x.name) + '<' +
        fmt(x.arguments) + '>' +
        (x.body ? fmt(x.body) : "") + ';';
}

string json(Specialization const& x)
{
    return json_eop(
        "specialization",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("arguments", json(x.arguments)) + ',' +
            json_member("body", json(x.body))
        )
    );
}

Eop prune(Specialization const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval arguments_eval{eval};
    Eop arguments{prune(x.arguments, arguments_eval)};

    Eval body_eval{eval};
    std::optional<Eop> body;
    if (x.body) body = prune(*x.body, body_eval);

    return Eop{Specialization{name, arguments, body}};
}

string fmt(Template_decl const& x)
{
    return
        "template <" +
        fmt(x.parameters) + ">" +
        (x.constraint ? ' ' + fmt(x.constraint) : "");
}

string json(Template_decl const& x)
{
    return json_eop(
        "template_decl",
        json_object(
            json_member("parameters", json(x.parameters)) + ',' +
            json_member("constraint", json(x.constraint))
        )
    );
}

Eop prune(Template_decl const& x, Eval& eval)
{
    Eval parameters_eval{eval};
    std::optional<Eop> parameters;
    if (x.parameters) parameters = prune(*x.parameters, parameters_eval);

    Eval constraint_eval{eval};
    std::optional<Eop> constraint;
    if (x.constraint) constraint = prune(*x.constraint, constraint_eval);

    return Eop{Template_decl{parameters, constraint}};
}

string fmt(Constraint const& x)
{
    return "requires(" + fmt(x.value) + ")";
}

string json(Constraint const& x)
{
    return json_eop("constraint", json(x.value));
}

Eop prune(Constraint const& x, Eval& eval)
{
    return Eop{Constraint{prune(x.value, eval)}};
}

string fmt(Template_name const& x)
{
    return fmt(x.name) + (x.arguments ? ('<' + fmt(x.arguments) + '>') : "");
}

string json(Template_name const& x)
{
    return json_eop(
        "template_name",
        json_object(
            json_member("name", json(x.name)) + ',' +
            json_member("arguments", json(x.arguments))
        )
    );
}

Eop prune(Template_name const& x, Eval& eval)
{
    Eval name_eval{eval};
    Eop name{prune(x.name, name_eval)};

    Eval arguments_eval{eval};
    std::optional<Eop> arguments;
    if (x.arguments) arguments = prune(*x.arguments, arguments_eval);

    return Eop{Template_name{name, arguments}};
}

string fmt(Additive_list const& x)
{
    return to_csv(x.additive, x.additives, ", ", fmt_formatter);
}

string json(Additive_list const& x)
{
    return json_eop("additive_list", json_array(x.additive, x.additives));
}

Eop prune(Additive_list const& x, Eval& eval)
{
    Eval additive_eval;
    return Eop{Additive_list{prune(x.additive, additive_eval), prune(x.additives, eval)}};
}

string fmt(Declaration const& x)
{
    return fmt(x.value);
}

string json(Declaration const& x)
{
    return json_eop("declaration", json(x.value));
}

Eop prune(Declaration const& x, Eval& eval)
{
    return Eop{Declaration{prune(x.value, eval)}};
}

string fmt(Declaration_list const& x)
{
    return to_csv(x.value, "\n", fmt_formatter) + '\n';
}

string json(Declaration_list const& x)
{
    return json_eop("declaration_list", json_array(x.value));
}

Eop prune(Declaration_list const& x, Eval& eval)
{
    return Eop{Declaration_list{prune(x.value, eval)}};
}

string fmt(vector<Eop> const& xs)
{
    string ret;

    for (auto const& x : xs)
    {
        ret += fmt(x);
    }

    return ret;
}

string json(vector<Eop> const& xs)
{
    return json_array(xs);
}

vector<Eop> prune(vector<Eop> const& xs, Eval& eval)
{
    vector<Eop> ret;
    ret.reserve(xs.size());

    for (auto const& x : xs)
    {
        Eval member_eval{eval};
        Eop value = prune(x, member_eval);
        if (!fmt(value).empty()) {
            ret.emplace_back(value);
        }
    }

    return ret;
}
