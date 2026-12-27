#include <chrono>
#include <cmath>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iterator>
#include <limits>
#include <sstream>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

#include "eop_ast.h"
#include "eop_parser.h"
#include "eop_console.h"
#include "eop_files.h"

struct Regression
{
    std::string_view statement;
    std::string_view expected;
};

Eop expected_additive(Eop const& atom)
{
    Eop const post{Postfix{Eop{Primary{atom, false}}, {}}};
    Eop const prefix{Prefix{{Prefix::Type::none_v, post}}};
    return Eop{Additive{Eop{Multiplicative{prefix, {}}}, {}}};
}

Eop expected_expression(Eop const& atom)
{
    Eop const relational{Relational{expected_additive(atom), {}}};
    return Eop{Expression{Eop{Conjunction{Eop{Equality{relational, {}}}, {}}}, {}}};
}

struct GrammarCase
{
    std::string_view input;
    Eop expected;
    std::string_view remainder{};
};

struct GrammarGroup
{
    std::string_view name;
    Parsed_t<Eop> (*parser)(std::string_view);
    std::vector<GrammarCase> cases;
    std::vector<std::string_view> rejected;
    bool reject_prefix{};
    bool comment{};
};

struct GrammarAtoms
{
    Eop const a{Identifier{"a"}}, b{Identifier{"b"}}, c{Identifier{"c"}}, t{Identifier{"T"}};
    Eop const int_type{Basic_type{Basic_type::Type::int_v}};
    Eop const bool_type{Basic_type{Basic_type::Type::bool_v}};
    Eop const double_type{Basic_type{Basic_type::Type::double_v}};
    Eop const true_literal{Literal{Eop{Boolean{true}}}};
    Eop const one_literal{Literal{Eop{Integer{1}}}};
    Eop const pa{Primary{a, false}}, pb{Primary{b, false}}, pc{Primary{c, false}};
    Eop const poa{Postfix{pa, {}}}, pob{Postfix{pb, {}}}, poc{Postfix{pc, {}}};
    Eop const pra{Prefix{{Prefix::Type::none_v, poa}}};
    Eop const prb{Prefix{{Prefix::Type::none_v, pob}}};
    Eop const prc{Prefix{{Prefix::Type::none_v, poc}}};
    Eop const ma{Multiplicative{pra, {}}}, mb{Multiplicative{prb, {}}}, mc{Multiplicative{prc, {}}};
    Eop const aa{Additive{ma, {}}}, ab{Additive{mb, {}}}, ac{Additive{mc, {}}};
    Eop const ra{Relational{aa, {}}}, rb{Relational{ab, {}}}, rc{Relational{ac, {}}};
    Eop const ea{Equality{ra, {}}}, eb{Equality{rb, {}}}, ec{Equality{rc, {}}};
    Eop const ca{Conjunction{ea, {}}}, cb{Conjunction{eb, {}}}, cc{Conjunction{ec, {}}};
    Eop const xa{Expression{ca, {}}}, xb{Expression{cb, {}}}, xc{Expression{cc, {}}};
    Eop const xt = expected_expression(t), xi = expected_expression(int_type);
    Eop const xtrue = expected_expression(true_literal);
    Eop const expressions{Expression_list{xa, {xb, xc}}};
    Eop const one_expression{Expression_list{xa, {}}};
    Eop const simple{Simple_statement{xa}};
    Eop const assignment{Assignment{xa, xb}};
    Eop const construction{Construction{xt, a, {}}};
    Eop const typedef_node{Typedef{xt, a}};
    Eop const statement{Statement{{}, simple}};
    Eop const statement_b{Statement{{}, Eop{Simple_statement{xb}}}};
    Eop const statement_c{Statement{{}, Eop{Simple_statement{xc}}}};
    Eop const compound{Compound{{}}}, body{Body{compound}};
    Eop const compound_one{Compound{{statement}}};
    Eop const compound_many{Compound{{statement, statement_b, statement_c}}};
    Eop const parameter{Parameter{xt, a}}, parameter_b{Parameter{xi, b}};
    Eop const parameters{Parameter_list{parameter, {parameter_b}}};
    Eop const one_parameter{Parameter_list{parameter, {}}};
    Eop const structure_name{Structure_name{a}};
    Eop const data_member{Data_member{xt, a, {}}};
    Eop const member{Member{data_member}};
    Eop const structure_body{Structure_body{{}}};
    Eop const structure{Structure{structure_name, structure_body}};
    Eop const initializer{Initializer{a, {}}};
    Eop const initializer_b{Initializer{b, one_expression}};
    Eop const initializers{Initializer_list{initializer, {initializer_b}}};
    Eop const constructor{Constructor{structure_name, {}, {}, body}};
    Eop const destructor{Destructor{structure_name, body}};
    Eop const assign{Assign{parameter, body}};
    Eop const apply{Apply{xt, {}, body}};
    Eop const index{Index{xt, parameter, body}};
    Eop const procedure_name{Procedure_name{a}};
    Eop const procedure{Procedure{{}, procedure_name, {}, body}};
    Eop const return_node{Return{{}}};
    Eop const conditional{Conditional{xa, statement, {}}};
    Eop const while_node{While{xa, statement}};
    Eop const do_node{Do{xa, statement}};
    Eop const goto_node{Goto{a}};
    Eop const break_node{Break{}};
    Eop const case_node{Case{xa, {}}};
    Eop const case_one{Case{xa, {statement}}};
    Eop const constraint{Constraint{xa}};
    Eop const template_decl{Template_decl{{}, {}}};
    Eop const template_parameters{Parameter_list{Eop{Parameter{expected_expression(Eop{Typename{}}), t}}, {}}};
    Eop const template_decl_t{Template_decl{template_parameters, {}}};
    Eop const arguments{Additive_list{aa, {ab, ac}}};
    Eop const one_argument{Additive_list{aa, {}}};
    Eop const template_name{Template_name{t, one_argument}};
    Eop const template_type = expected_expression(template_name);
    Eop const specialization{Specialization{structure_name, one_argument, {}}};
    Eop const template_node{Template{template_decl, structure}};
    Eop const enumeration{Enumeration{a, Eop{Identifier_list{b, {c}}}}};
    Eop const declaration{Declaration{procedure}};
    Eop const add_bc{Multiplicative{prb, {{Multiplicative::Type::mul_v, prc}}}};
    Eop const precedence_additive{Additive{ma, {{Additive::Type::plus_v, add_bc}}}};
    Eop const precedence_expression{Expression{Eop{Conjunction{
        Eop{Equality{Eop{Relational{precedence_additive, {}}}, {}}}, {}}}, {}}};
    Eop const grouped_postfix{Postfix{Eop{Primary{xa, true}}, {}}};
    Eop const grouped_expression{Expression{Eop{Conjunction{Eop{Equality{Eop{Relational{
        Eop{Additive{Eop{Multiplicative{Eop{Prefix{{Prefix::Type::none_v, grouped_postfix}}}, {}}}, {}}}, {}}}, {}}}, {}}}, {}}};

};

GrammarGroup grammar_identifier(GrammarAtoms const& atoms)
{
    return {"identifier", eop_identifier, {
            {"a", atoms.a}, {"ab", Eop{Identifier{"ab"}}}, {"_", Eop{Identifier{"_"}}},
            {"_a01", Eop{Identifier{"_a01"}}}, {"A_b9", Eop{Identifier{"A_b9"}}},
            {"interval", Eop{Identifier{"interval"}}}, {"a+b", atoms.a, "+b"},
            {"a\t", atoms.a, "\t"}
        }, {"", "1a", "true", "int", "while", " a"}, true};
}

GrammarGroup grammar_literal(GrammarAtoms const& atoms)
{
    return {"literal", eop_literal, {
            {"true", atoms.true_literal}, {"false", Eop{Literal{Eop{Boolean{false}}}}},
            {"1", atoms.one_literal}, {"1.05", Eop{Literal{Eop{Real{1.05}}}}},
            {"true\t", atoms.true_literal, "\t"}
        }, {"", ".", "true_value", "99999999999"}, true};
}

GrammarGroup grammar_boolean(GrammarAtoms const&)
{
    return {"boolean", eop_boolean, {
            {"true", Eop{Boolean{true}}}, {"false", Eop{Boolean{false}}},
            {"true!", Eop{Boolean{true}}, "!"}, {"false\n", Eop{Boolean{false}}, "\n"}
        }, {"", "True", "true0", "false_"}, true};
}

GrammarGroup grammar_integer(GrammarAtoms const&)
{
    return {"integer", eop_integer, {
            {"0", Eop{Integer{0}}}, {"1", Eop{Integer{1}}}, {"0123", Eop{Integer{123}}},
            {"2147483647", Eop{Integer{2147483647}}}, {"12x", Eop{Integer{12}}, "x"},
            {"12\t", Eop{Integer{12}}, "\t"}
        }, {"", "-1", "2147483648", "99999999999"}, true};
}

GrammarGroup grammar_real(GrammarAtoms const&)
{
    return {"real", eop_real, {
            {"1.", Eop{Real{1.0}}}, {".5", Eop{Real{0.5}}}, {"1.05", Eop{Real{1.05}}},
            {"0.001", Eop{Real{0.001}}}, {"3.14159265358979", Eop{Real{3.14159265358979}}},
            {"1.5x", Eop{Real{1.5}}, "x"}, {"1.05\t", Eop{Real{1.05}}, "\t"}
        }, {"", ".", "1", "-1.0", "1e3"}, true};
}

GrammarGroup grammar_comment(GrammarAtoms const&)
{
    return {"comment", eop_comment, {
            {"//\n", Eop{Comment{""}}}, {"//a\n", Eop{Comment{"a"}}}, {"//text\n", Eop{Comment{"text"}}},
            {"// a b\r\n", Eop{Comment{" a b"}}}, {"//text\nnext", Eop{Comment{"text"}}, "next"}
        }, {"", "/text\n", "//text"}, true, true};
}

GrammarGroup grammar_basic_type(GrammarAtoms const& atoms)
{
    return {"basic_type", eop_basic_type, {
            {"bool", atoms.bool_type}, {"int", atoms.int_type}, {"double", atoms.double_type},
            {"int\t", atoms.int_type, "\t"}
        }, {"", "void", "integer", "doubled", " int"}, true};
}

GrammarGroup grammar_expression(GrammarAtoms const& atoms)
{
    return {"expression", eop_expression, {
            {"a", atoms.xa}, {"a || b", Eop{Expression{atoms.ca, {atoms.cb}}}},
            {"a||b||c", Eop{Expression{atoms.ca, {atoms.cb, atoms.cc}}}},
            {"a || b && c", Eop{Expression{atoms.ca, {Eop{Conjunction{atoms.eb, {atoms.ec}}}}}}},
            {"a && b || c", Eop{Expression{Eop{Conjunction{atoms.ea, {atoms.eb}}}, {atoms.cc}}}},
            {"a + b * c", atoms.precedence_expression}, {"(a)", atoms.grouped_expression},
            {" \ta\n || b", Eop{Expression{atoms.ca, {atoms.cb}}}}, {"a)", atoms.xa, ")"}
        }, {"", ")", "a +", "a ||", "a &&"}};
}

GrammarGroup grammar_conjunction(GrammarAtoms const& atoms)
{
    return {"conjunction", eop_conjunction, {
            {"a", atoms.ca}, {"a && b", Eop{Conjunction{atoms.ea, {atoms.eb}}}},
            {"a&&b&&c", Eop{Conjunction{atoms.ea, {atoms.eb, atoms.ec}}}},
            {"a \t&&\n b", Eop{Conjunction{atoms.ea, {atoms.eb}}}}, {"a || b", atoms.ca, " || b"}
        }, {"", "&&a", "a &&"}};
}

GrammarGroup grammar_equality(GrammarAtoms const& atoms)
{
    return {"equality", eop_equality, {
            {"a", atoms.ea}, {"a == b", Eop{Equality{atoms.ra, {{Equality::Type::eq_v, atoms.rb}}}}},
            {"a != b", Eop{Equality{atoms.ra, {{Equality::Type::ne_v, atoms.rb}}}}},
            {"a==b!=c", Eop{Equality{atoms.ra, {{Equality::Type::eq_v, atoms.rb}, {Equality::Type::ne_v, atoms.rc}}}}},
            {"a\t==\n b", Eop{Equality{atoms.ra, {{Equality::Type::eq_v, atoms.rb}}}}}, {"a&&b", atoms.ea, "&&b"}
        }, {"", "==a", "a=="}};
}

GrammarGroup grammar_relational(GrammarAtoms const& atoms)
{
    return {"relational", eop_relational, {
            {"a", atoms.ra}, {"a < b", Eop{Relational{atoms.aa, {{Relational::Type::lt_v, atoms.ab}}}}},
            {"a > b", Eop{Relational{atoms.aa, {{Relational::Type::gt_v, atoms.ab}}}}},
            {"a <= b", Eop{Relational{atoms.aa, {{Relational::Type::le_v, atoms.ab}}}}},
            {"a >= b", Eop{Relational{atoms.aa, {{Relational::Type::ge_v, atoms.ab}}}}},
            {"a<b>c<=a>=b", Eop{Relational{atoms.aa, {{Relational::Type::lt_v, atoms.ab},
                {Relational::Type::gt_v, atoms.ac}, {Relational::Type::le_v, atoms.aa}, {Relational::Type::ge_v, atoms.ab}}}}},
            {"a\t<\n b", Eop{Relational{atoms.aa, {{Relational::Type::lt_v, atoms.ab}}}}}, {"a==b", atoms.ra, "==b"}
        }, {"", "<a", "a<"}};
}

GrammarGroup grammar_additive(GrammarAtoms const& atoms)
{
    return {"additive", eop_additive, {
            {"a", atoms.aa}, {"a + b", Eop{Additive{atoms.ma, {{Additive::Type::plus_v, atoms.mb}}}}},
            {"a - b", Eop{Additive{atoms.ma, {{Additive::Type::minus_v, atoms.mb}}}}},
            {"a-b+c", Eop{Additive{atoms.ma, {{Additive::Type::minus_v, atoms.mb}, {Additive::Type::plus_v, atoms.mc}}}}},
            {"a\t+\n b", Eop{Additive{atoms.ma, {{Additive::Type::plus_v, atoms.mb}}}}}, {"a<b", atoms.aa, "<b"}
        }, {"", "+a", "a+"}};
}

GrammarGroup grammar_multiplicative(GrammarAtoms const& atoms)
{
    return {"multiplicative", eop_multiplicative, {
            {"a", atoms.ma}, {"a * b", Eop{Multiplicative{atoms.pra, {{Multiplicative::Type::mul_v, atoms.prb}}}}},
            {"a / b", Eop{Multiplicative{atoms.pra, {{Multiplicative::Type::quot_v, atoms.prb}}}}},
            {"a % b", Eop{Multiplicative{atoms.pra, {{Multiplicative::Type::rem_v, atoms.prb}}}}},
            {"a/b*c%a", Eop{Multiplicative{atoms.pra, {{Multiplicative::Type::quot_v, atoms.prb},
                {Multiplicative::Type::mul_v, atoms.prc}, {Multiplicative::Type::rem_v, atoms.pra}}}}},
            {"a\t*\n b", Eop{Multiplicative{atoms.pra, {{Multiplicative::Type::mul_v, atoms.prb}}}}}, {"a+b", atoms.ma, "+b"}
        }, {"", "*a", "a*"}};
}

GrammarGroup grammar_prefix(GrammarAtoms const& atoms)
{
    return {"prefix", eop_prefix, {
            {"a", atoms.pra}, {"-a", Eop{Prefix{{Prefix::Type::neg_v, atoms.poa}}}},
            {"!a", Eop{Prefix{{Prefix::Type::not_v, atoms.poa}}}},
            {"const a", Eop{Prefix{{Prefix::Type::const_v, atoms.poa}}}},
            {"const\ta", Eop{Prefix{{Prefix::Type::const_v, atoms.poa}}}}, {"a*", atoms.pra, "*"}
        }, {"", "-", "!", "--a", "const"}};
}

GrammarGroup grammar_postfix(GrammarAtoms const& atoms)
{
    return {"postfix", eop_postfix, {
            {"a", atoms.poa}, {"a.b", Eop{Postfix{atoms.pa, {{Postfix::Type::id_v, atoms.b}}}}},
            {"a()", Eop{Postfix{atoms.pa, {{Postfix::Type::exprs_v, Eop{std::optional<Eop>{}}}}}}},
            {"a(b)", Eop{Postfix{atoms.pa, {{Postfix::Type::exprs_v, Eop{std::optional<Eop>{
                Eop{Expression_list{atoms.xb, {}}}}}}}}}},
            {"a(a,b,c)", Eop{Postfix{atoms.pa, {{Postfix::Type::exprs_v, Eop{std::optional<Eop>{atoms.expressions}}}}}}},
            {"a[b]", Eop{Postfix{atoms.pa, {{Postfix::Type::index_v, atoms.xb}}}}},
            {"a&", Eop{Postfix{atoms.pa, {{Postfix::Type::ref_v, Eop{Ref{}}}}}}},
            {"a.b(c)[a]&", Eop{Postfix{atoms.pa, {{Postfix::Type::id_v, atoms.b},
                {Postfix::Type::exprs_v, Eop{std::optional<Eop>{Eop{Expression_list{atoms.xc, {}}}}}},
                {Postfix::Type::index_v, atoms.xa}, {Postfix::Type::ref_v, Eop{Ref{}}}}}}},
            {"a \t. b", Eop{Postfix{atoms.pa, {{Postfix::Type::id_v, atoms.b}}}}}, {"a&&b", atoms.poa, "&&b"}
        }, {"", "()", "a.", "a[", "a("}};
}

GrammarGroup grammar_typename(GrammarAtoms const&)
{
    return {"typename", eop_typename, {
            {"typename", Eop{Typename{}}}, {"typename<T>", Eop{Typename{}}, "<T>"},
            {"typename\t", Eop{Typename{}}, "\t"}
        }, {"", "typenamex", "T"}, true};
}

GrammarGroup grammar_primary(GrammarAtoms const& atoms)
{
    return {"primary", eop_primary, {
            {"a", atoms.pa}, {"true", Eop{Primary{atoms.true_literal, false}}}, {"1", Eop{Primary{atoms.one_literal, false}}},
            {"1.5", Eop{Primary{Eop{Literal{Eop{Real{1.5}}}}, false}}},
            {"(a)", Eop{Primary{atoms.xa, true}}}, {"( a )", Eop{Primary{atoms.xa, true}}},
            {"int", Eop{Primary{atoms.int_type, false}}}, {"T<a>", Eop{Primary{atoms.template_name, false}}},
            {"typename", Eop{Primary{Eop{Typename{}}, false}}}, {"a.b", atoms.pa, ".b"}
        }, {"", "()", "(a", "1.5.6"}};
}

GrammarGroup grammar_expression_list(GrammarAtoms const& atoms)
{
    return {"expression_list", eop_expression_list, {
            {"a", atoms.one_expression}, {"a,b", Eop{Expression_list{atoms.xa, {atoms.xb}}}},
            {"a,b,c", atoms.expressions}, {"a , \tb", Eop{Expression_list{atoms.xa, {atoms.xb}}}},
            {"a)", atoms.one_expression, ")"}, {"a,", atoms.one_expression, ","}
        }, {"", ",a", "a,"}};
}

GrammarGroup grammar_enumeration(GrammarAtoms const& atoms)
{
    return {"enumeration", eop_enumeration, {
            {"enum a{b};", Eop{Enumeration{atoms.a, Eop{Identifier_list{atoms.b, {}}}}}},
            {"enum a{b,c};", atoms.enumeration},
            {"enum a { a, b, c };", Eop{Enumeration{atoms.a, Eop{Identifier_list{atoms.a, {atoms.b, atoms.c}}}}}}
        }, {"", "enum a{};", "enum a{b}", "enum a{b,};"}};
}

GrammarGroup grammar_identifier_list(GrammarAtoms const& atoms)
{
    return {"identifier_list", eop_identifier_list, {
            {"a", Eop{Identifier_list{atoms.a, {}}}}, {"a,b", Eop{Identifier_list{atoms.a, {atoms.b}}}},
            {"a,b,c", Eop{Identifier_list{atoms.a, {atoms.b, atoms.c}}}}, {"a ,\tb", Eop{Identifier_list{atoms.a, {atoms.b}}}},
            {"a}", Eop{Identifier_list{atoms.a, {}}}, "}"}
        }, {"", ",a", "a,"}};
}

GrammarGroup grammar_structure(GrammarAtoms const& atoms)
{
    return {"structure", eop_structure, {
            {"struct a;", Eop{Structure{atoms.structure_name, {}}}},
            {"struct a{};", atoms.structure}, {"struct a { };", atoms.structure},
            {"struct a{T a;};", Eop{Structure{atoms.structure_name, Eop{Structure_body{{atoms.member}}}}}}
        }, {"", "struct;", "struct a{}", "struct a{T a;}"}};
}

GrammarGroup grammar_structure_name(GrammarAtoms const& atoms)
{
    return {"structure_name", eop_structure_name, {
            {"a", atoms.structure_name}, {"a<T>", atoms.structure_name, "<T>"},
            {"a\t", atoms.structure_name, "\t"}
        }, {"", "int", "1a"}, true};
}

GrammarGroup grammar_structure_body(GrammarAtoms const& atoms)
{
    return {"structure_body", eop_structure_body, {
            {"{}", atoms.structure_body}, {"{ }", atoms.structure_body},
            {"{T a;}", Eop{Structure_body{{atoms.member}}}},
            {"{T a; T b; typedef T c;}", Eop{Structure_body{{atoms.member,
                Eop{Member{Eop{Data_member{atoms.xt, atoms.b, {}}}}}, Eop{Member{Eop{Typedef{atoms.xt, atoms.c}}}}}}}}
        }, {"", "{", "{a;}", "{T a}"}};
}

GrammarGroup grammar_member(GrammarAtoms const& atoms)
{
    return {"member", eop_member, {
            {"T a;", atoms.member}, {"a(){}", Eop{Member{atoms.constructor}}},
            {"~a(){}", Eop{Member{atoms.destructor}}},
            {"void operator=(T a){}", Eop{Member{atoms.assign}}},
            {"T operator()(){}", Eop{Member{atoms.apply}}},
            {"T operator[](T a){}", Eop{Member{atoms.index}}},
            {"typedef T a;", Eop{Member{atoms.typedef_node}}}
        }, {"", "a;", "a()", "T operator[](){}"}};
}

GrammarGroup grammar_data_member(GrammarAtoms const& atoms)
{
    return {"data_member", eop_data_member, {
            {"T a;", atoms.data_member}, {"T a[b];", Eop{Data_member{atoms.xt, atoms.a, atoms.xb}}},
            {"T\ta [ b ];", Eop{Data_member{atoms.xt, atoms.a, atoms.xb}}},
            {"T<a> b;", Eop{Data_member{atoms.template_type, atoms.b, {}}}}
        }, {"", "T;", "T a", "T a[];"}};
}

GrammarGroup grammar_constructor(GrammarAtoms const& atoms)
{
    return {"constructor", eop_constructor, {
            {"a(){}", atoms.constructor}, {"a( ) { }", atoms.constructor},
            {"a(T a){}", Eop{Constructor{atoms.structure_name, atoms.one_parameter, {}, atoms.body}}},
            {"a(T a,int b):a(),b(a){}", Eop{Constructor{atoms.structure_name, atoms.parameters, atoms.initializers, atoms.body}}},
            {"a():a(){}", Eop{Constructor{atoms.structure_name, {}, Eop{Initializer_list{atoms.initializer, {}}}, atoms.body}}}
        }, {"", "a();", "a(T a)"}};
}

GrammarGroup grammar_destructor(GrammarAtoms const& atoms)
{
    return {"destructor", eop_destructor, {
            {"~a(){}", atoms.destructor}, {"~ a ( ) { }", atoms.destructor}
        }, {"", "~a();", "~a(T a){}"}};
}

GrammarGroup grammar_assign(GrammarAtoms const& atoms)
{
    return {"assign", eop_assign, {
            {"void operator=(T a){}", atoms.assign}, {"void \toperator = ( T a ) { }", atoms.assign}
        }, {"", "T operator=(T a){}", "void operator=(){}", "void operator=(T a);"}};
}

GrammarGroup grammar_apply(GrammarAtoms const& atoms)
{
    return {"apply", eop_apply, {
            {"T operator()(){}", atoms.apply}, {"T operator()(T a){}", Eop{Apply{atoms.xt, atoms.one_parameter, atoms.body}}},
            {"T operator()(T a,int b){}", Eop{Apply{atoms.xt, atoms.parameters, atoms.body}}},
            {"T \toperator ( ) ( ) { }", atoms.apply},
            {"T<a> operator()(){}", Eop{Apply{atoms.template_type, {}, atoms.body}}},
            {"void operator()(){}", Eop{Apply{{}, {}, atoms.body}}},
            {"void operator()(T a){}", Eop{Apply{{}, atoms.one_parameter, atoms.body}}},
            {"void operator()(T a,int b){}", Eop{Apply{{}, atoms.parameters, atoms.body}}},
            {"void \toperator ( ) ( ) { }", Eop{Apply{{}, {}, atoms.body}}}
        }, {"", "T operator()();", "T operator(){}", "T operator()(,){}", "voidoperator()(){}"}};
}

GrammarGroup grammar_index(GrammarAtoms const& atoms)
{
    return {"index", eop_index, {
            {"T operator[](T a){}", atoms.index}, {"T operator [ ] ( T a ) { }", atoms.index},
            {"T<a> operator[](T a){}", Eop{Index{atoms.template_type, atoms.parameter, atoms.body}}}
        }, {"", "T operator[](){}", "T operator[](T a,T b){}", "T operator[](T a);", "void operator[](T a){}"}};
}

GrammarGroup grammar_initializer_list(GrammarAtoms const& atoms)
{
    return {"initializer_list", eop_initializer_list, {
            {"a()", Eop{Initializer_list{atoms.initializer, {}}}}, {"a(),b(a)", atoms.initializers},
            {"a(),b(a),c()", Eop{Initializer_list{atoms.initializer, {atoms.initializer_b, Eop{Initializer{atoms.c, {}}}}}}},
            {"a() ,\tb(a)", atoms.initializers}
        }, {"", ",a()", "a(),"}};
}

GrammarGroup grammar_initializer(GrammarAtoms const& atoms)
{
    return {"initializer", eop_initializer, {
            {"a()", atoms.initializer}, {"a(a)", Eop{Initializer{atoms.a, atoms.one_expression}}},
            {"a(a,b,c)", Eop{Initializer{atoms.a, atoms.expressions}}}, {"a ( )", atoms.initializer}
        }, {"", "a", "a(", "a(,)"}};
}

GrammarGroup grammar_procedure(GrammarAtoms const& atoms)
{
    return {"procedure", eop_procedure, {
            {"void a(){}", atoms.procedure}, {"void a();", Eop{Procedure{{}, atoms.procedure_name, {}, {}}}},
            {"T a(){}", Eop{Procedure{atoms.xt, atoms.procedure_name, {}, atoms.body}}},
            {"void a(T a){}", Eop{Procedure{{}, atoms.procedure_name, atoms.one_parameter, atoms.body}}},
            {"void a(T a,int b){}", Eop{Procedure{{}, atoms.procedure_name, atoms.parameters, atoms.body}}},
            {"void \ta ( ) { }", atoms.procedure},
            {"T operator+(T a){}", Eop{Procedure{atoms.xt,
                Eop{Procedure_name{Eop{Operator{Operator::Type::plus_v}}}}, atoms.one_parameter, atoms.body}}},
            {"T<a> b(){}", Eop{Procedure{atoms.template_type, Eop{Procedure_name{atoms.b}}, {}, atoms.body}}}
        }, {"", "void a()", "void a(,){}", "void a{}"}};
}

GrammarGroup grammar_procedure_name(GrammarAtoms const& atoms)
{
    return {"procedure_name", eop_procedure_name, {
            {"a", atoms.procedure_name}, {"operator+", Eop{Procedure_name{Eop{Operator{Operator::Type::plus_v}}}}},
            {"a()", atoms.procedure_name, "()"}, {"a\t", atoms.procedure_name, "\t"}
        }, {"", "return", "operator!="}, true};
}

GrammarGroup grammar_operator(GrammarAtoms const&)
{
    return {"operator", eop_operator, {
            {"operator==", Eop{Operator{Operator::Type::eq_v}}}, {"operator<", Eop{Operator{Operator::Type::lt_v}}},
            {"operator+", Eop{Operator{Operator::Type::plus_v}}}, {"operator-", Eop{Operator{Operator::Type::minus_v}}},
            {"operator*", Eop{Operator{Operator::Type::mul_v}}}, {"operator/", Eop{Operator{Operator::Type::quot_v}}},
            {"operator%", Eop{Operator{Operator::Type::rem_v}}},
            {"operator<=", Eop{Operator{Operator::Type::lt_v}}, "="},
            {"operator+\t", Eop{Operator{Operator::Type::plus_v}}, "\t"}
        }, {"", "operator", "operator!=", "operator&", "operator <"}, true};
}

GrammarGroup grammar_parameter_list(GrammarAtoms const& atoms)
{
    return {"parameter_list", eop_parameter_list, {
            {"T a", atoms.one_parameter}, {"T a,int b", atoms.parameters},
            {"T a,int b,double c", Eop{Parameter_list{atoms.parameter, {atoms.parameter_b,
                Eop{Parameter{expected_expression(atoms.double_type), atoms.c}}}}}},
            {"T a ,\t int b", atoms.parameters}, {"T a)", atoms.one_parameter, ")"}
        }, {"", ",T a", "T a,"}};
}

GrammarGroup grammar_parameter(GrammarAtoms const& atoms)
{
    return {"parameter", eop_parameter, {
            {"T", Eop{Parameter{atoms.xt, {}}}}, {"T a", atoms.parameter}, {"T\ta", atoms.parameter},
            {"T a,b", atoms.parameter, ",b"}, {"int", Eop{Parameter{atoms.xi, {}}}},
            {"T<a> b", Eop{Parameter{atoms.template_type, atoms.b}}}
        }, {"", ")", "int int"}};
}

GrammarGroup grammar_body(GrammarAtoms const& atoms)
{
    return {"body", eop_body, {
            {"{}", atoms.body}, {"{ }", atoms.body}, {"{a;}", Eop{Body{atoms.compound_one}}},
            {"{a;b;c;}", Eop{Body{atoms.compound_many}}}
        }, {"", "a;", "{", "{a}"}};
}

GrammarGroup grammar_statement(GrammarAtoms const& atoms)
{
    return {"statement", eop_statement, {
            {"a;", atoms.statement}, {"a = b;", Eop{Statement{{}, atoms.assignment}}},
            {"T a;", Eop{Statement{{}, atoms.construction}}}, {"typedef T a;", Eop{Statement{{}, atoms.typedef_node}}},
            {"return;", Eop{Statement{{}, Eop{Control_statement{atoms.return_node}}}}},
            {"a: b;", Eop{Statement{atoms.a, Eop{Simple_statement{atoms.xb}}}}},
            {"a : return;", Eop{Statement{atoms.a, Eop{Control_statement{atoms.return_node}}}}}
        }, {"", "a", "a:", "if(a)"}};
}

GrammarGroup grammar_simple_statement(GrammarAtoms const& atoms)
{
    return {"simple_statement", eop_simple_statement, {
            {"a;", atoms.simple}, {"a \t;", atoms.simple}, {"a;b;", atoms.simple, "b;"}
        }, {"", "a", "a = b;"}};
}

GrammarGroup grammar_assignment(GrammarAtoms const& atoms)
{
    return {"assignment", eop_assignment, {
            {"a=b;", atoms.assignment}, {"a =\t b ;", atoms.assignment}, {"a=b;c;", atoms.assignment, "c;"}
        }, {"", "a=b", "a=;", "=b;"}};
}

GrammarGroup grammar_construction(GrammarAtoms const& atoms)
{
    return {"construction", eop_construction, {
            {"T a;", atoms.construction}, {"T\ta ;", atoms.construction},
            {"T a(a);", Eop{Construction{atoms.xt, atoms.a, Eop{Initialization{atoms.one_expression, {}}}}}},
            {"T a(a,b,c);", Eop{Construction{atoms.xt, atoms.a, Eop{Initialization{atoms.expressions, {}}}}}},
            {"T a=b;", Eop{Construction{atoms.xt, atoms.a, Eop{Initialization{{}, atoms.xb}}}}},
            {"T<a> b;", Eop{Construction{atoms.template_type, atoms.b, {}}}}
        }, {"", "T;", "T a", "T a();"}};
}

GrammarGroup grammar_initialization(GrammarAtoms const& atoms)
{
    return {"initialization", eop_initialization, {
            {"(a)", Eop{Initialization{atoms.one_expression, {}}}},
            {"(a,b,c)", Eop{Initialization{atoms.expressions, {}}}},
            {"=a", Eop{Initialization{{}, atoms.xa}}}, {"( a , b )", Eop{Initialization{Eop{Expression_list{atoms.xa, {atoms.xb}}}, {}}}},
            {"=\t a", Eop{Initialization{{}, atoms.xa}}}
        }, {"", "()", "=", "(a,)"}};
}

GrammarGroup grammar_control_statement(GrammarAtoms const& atoms)
{
    return {"control_statement", eop_control_statement, {
            {"return;", Eop{Control_statement{atoms.return_node}}}, {"if(a)a;", Eop{Control_statement{atoms.conditional}}},
            {"switch(a){}", Eop{Control_statement{Eop{Switch{atoms.xa, {}}}}}},
            {"while(a)a;", Eop{Control_statement{atoms.while_node}}}, {"do a; while(a);", Eop{Control_statement{atoms.do_node}}},
            {"{}", Eop{Control_statement{atoms.compound}}}, {"break;", Eop{Control_statement{atoms.break_node}}},
            {"goto a;", Eop{Control_statement{atoms.goto_node}}}
        }, {"", "a;", "return", "if()a;"}};
}

GrammarGroup grammar_return(GrammarAtoms const& atoms)
{
    return {"return", eop_return, {
            {"return;", atoms.return_node}, {"return a;", Eop{Return{atoms.xa}}},
            {"return(a);", Eop{Return{atoms.grouped_expression}}}, {"return \t a ;", Eop{Return{atoms.xa}}}
        }, {"", "return", "return();", "return =;"}};
}

GrammarGroup grammar_conditional(GrammarAtoms const& atoms)
{
    return {"conditional", eop_conditional, {
            {"if(a)a;", atoms.conditional}, {"if(a)a;else b;", Eop{Conditional{atoms.xa, atoms.statement, atoms.statement_b}}},
            {"if ( a ) a; else b;", Eop{Conditional{atoms.xa, atoms.statement, atoms.statement_b}}},
            {"if(a)a;else if(b)c;", Eop{Conditional{atoms.xa, atoms.statement,
                Eop{Statement{{}, Eop{Control_statement{Eop{Conditional{atoms.xb, atoms.statement_c, {}}}}}}}}}}
        }, {"", "if()a;", "if(a)", "if(a)a;else"}};
}

GrammarGroup grammar_switch(GrammarAtoms const& atoms)
{
    return {"switch", eop_switch, {
            {"switch(a){}", Eop{Switch{atoms.xa, {}}}}, {"switch ( a ) { }", Eop{Switch{atoms.xa, {}}}},
            {"switch(a){case a:}", Eop{Switch{atoms.xa, {atoms.case_node}}}},
            {"switch(a){case a:a;case b:b;c;}", Eop{Switch{atoms.xa, {atoms.case_one,
                Eop{Case{atoms.xb, {atoms.statement_b, atoms.statement_c}}}}}}}
        }, {"", "switch(){}", "switch(a)", "switch(a){a;}"}};
}

GrammarGroup grammar_case(GrammarAtoms const& atoms)
{
    return {"case", eop_case, {
            {"case a:", atoms.case_node}, {"case a:a;", atoms.case_one},
            {"case a:a;b;c;", Eop{Case{atoms.xa, {atoms.statement, atoms.statement_b, atoms.statement_c}}}},
            {"case \t a: a;", atoms.case_one}
        }, {"", "case:", "case a", "case a:a"}};
}

GrammarGroup grammar_while(GrammarAtoms const& atoms)
{
    return {"while", eop_while, {
            {"while(a)a;", atoms.while_node}, {"while ( a ) a;", atoms.while_node},
            {"while(true){}", Eop{While{atoms.xtrue, Eop{Statement{{}, Eop{Control_statement{atoms.compound}}}}}}}
        }, {"", "while()", "while(a)", "while()a;"}};
}

GrammarGroup grammar_do(GrammarAtoms const& atoms)
{
    return {"do", eop_do, {
            {"do a;while(a);", atoms.do_node}, {"do \t a; while ( a );", atoms.do_node},
            {"do{}while(a);", Eop{Do{atoms.xa, Eop{Statement{{}, Eop{Control_statement{atoms.compound}}}}}}}
        }, {"", "do a;", "do while(a);", "do a;while();"}};
}

GrammarGroup grammar_compound(GrammarAtoms const& atoms)
{
    return {"compound", eop_compound, {
            {"{}", atoms.compound}, {"{ \t }", atoms.compound}, {"{a;}", atoms.compound_one},
            {"{a;b;c;}", atoms.compound_many}
        }, {"", "{", "{a}", "{a;"}};
}

GrammarGroup grammar_break(GrammarAtoms const& atoms)
{
    return {"break", eop_break, {
            {"break;", atoms.break_node}, {"break \t;", atoms.break_node}, {"break;a;", atoms.break_node, "a;"}
        }, {"", "break", "breakfast;"}};
}

GrammarGroup grammar_goto(GrammarAtoms const& atoms)
{
    return {"goto", eop_goto, {
            {"goto a;", atoms.goto_node}, {"goto \ta ;", atoms.goto_node}, {"goto a;b;", atoms.goto_node, "b;"}
        }, {"", "goto;", "goto 1;", "goto a"}};
}

GrammarGroup grammar_typedef(GrammarAtoms const& atoms)
{
    return {"typedef", eop_typedef, {
            {"typedef T a;", atoms.typedef_node}, {"typedef\tT a ;", atoms.typedef_node},
            {"typedef T<a> b;", Eop{Typedef{atoms.template_type, atoms.b}}}
        }, {"", "typedef T;", "typedef T a", "typedef;"}};
}

GrammarGroup grammar_template(GrammarAtoms const& atoms)
{
    return {"template", eop_template, {
            {"template<>struct a{};", atoms.template_node},
            {"template<>void a(){}", Eop{Template{atoms.template_decl, atoms.procedure}}},
            {"template<>struct a<a>;", Eop{Template{atoms.template_decl, atoms.specialization}}},
            {"template < typename T > struct a{};", Eop{Template{atoms.template_decl_t, atoms.structure}}}
        }, {"", "template<>", "template<>a;", "template<>struct a{}"}};
}

GrammarGroup grammar_specialization(GrammarAtoms const& atoms)
{
    return {"specialization", eop_specialization, {
            {"struct a<a>;", atoms.specialization},
            {"struct a<a>{};", Eop{Specialization{atoms.structure_name, atoms.one_argument, atoms.structure_body}}},
            {"struct a<a,b,c>{};", Eop{Specialization{atoms.structure_name, atoms.arguments, atoms.structure_body}}},
            {"struct a < a > { };", Eop{Specialization{atoms.structure_name, atoms.one_argument, atoms.structure_body}}}
        }, {"", "struct a<>;", "struct a<a>", "struct a;"}};
}

GrammarGroup grammar_template_decl(GrammarAtoms const& atoms)
{
    return {"template_decl", eop_template_decl, {
            {"template<>", atoms.template_decl}, {"template < > ", atoms.template_decl, " "},
            {"template<typename T>", atoms.template_decl_t},
            {"template<typename T,int b>", Eop{Template_decl{Eop{Parameter_list{
                Eop{Parameter{expected_expression(Eop{Typename{}}), atoms.t}}, {atoms.parameter_b}}}, {}}}},
            {"template<>requires(a)", Eop{Template_decl{{}, atoms.constraint}}},
            {"template<typename T> requires(a)", Eop{Template_decl{atoms.template_parameters, atoms.constraint}}}
        }, {"", "template", "template<", "template<,>"}};
}

GrammarGroup grammar_constraint(GrammarAtoms const& atoms)
{
    return {"constraint", eop_constraint, {
            {"requires(a)", atoms.constraint}, {"requires ( a )", atoms.constraint},
            {"requires()", Eop{Constraint{Eop{std::optional<Eop>{}}}}},
            {"requires(a || b)", Eop{Constraint{Eop{Expression{atoms.ca, {atoms.cb}}}}}}
        }, {"", "requires", "requires(a"}};
}

GrammarGroup grammar_template_name(GrammarAtoms const& atoms)
{
    return {"template_name", eop_template_name, {
            {"T", Eop{Template_name{atoms.t, {}}}}, {"T\t", Eop{Template_name{atoms.t, {}}}, "\t"},
            {"T<a>", atoms.template_name},
            {"T<a,b,c>", Eop{Template_name{atoms.t, atoms.arguments}}},
            {"T < a , b >", Eop{Template_name{atoms.t, Eop{Additive_list{atoms.aa, {atoms.ab}}}}}},
            {"operator+", Eop{Template_name{Eop{Operator{Operator::Type::plus_v}}, {}}}},
            {"operator+<a>", Eop{Template_name{Eop{Operator{Operator::Type::plus_v}}, atoms.one_argument}}},
            {"T<T<a>>", Eop{Template_name{atoms.t, Eop{Additive_list{expected_additive(atoms.template_name), {}}}}}},
            {"T<", Eop{Template_name{atoms.t, {}}}, "<"}
        }, {"", "true", "T<>"}};
}

GrammarGroup grammar_additive_list(GrammarAtoms const& atoms)
{
    return {"additive_list", eop_additive_list, {
            {"a", atoms.one_argument}, {"a,b", Eop{Additive_list{atoms.aa, {atoms.ab}}}},
            {"a,b,c", atoms.arguments}, {"a , \tb", Eop{Additive_list{atoms.aa, {atoms.ab}}}},
            {"a>", atoms.one_argument, ">"}
        }, {"", ",a", "a,"}};
}

GrammarGroup grammar_declaration(GrammarAtoms const& atoms)
{
    return {"declaration", eop_declaration, {
            {"enum a{b,c};", Eop{Declaration{atoms.enumeration}}},
            {"struct a{};", Eop{Declaration{atoms.structure}}},
            {"void a(){}", atoms.declaration},
            {"template<>struct a{};", Eop{Declaration{atoms.template_node}}}
        }, {"", "a;", "void a()", "struct a{}"}};
}

GrammarGroup grammar_declaration_list(GrammarAtoms const& atoms)
{
    return {"declaration_list", eop_declaration_list, {
            {"", Eop{Declaration_list{{}}}},
            {"void a(){}\n", Eop{Declaration_list{{atoms.declaration}}}},
            {"void a(){}\nstruct a{};\n", Eop{Declaration_list{{atoms.declaration, Eop{Declaration{atoms.structure}}}}}},
            {"void a(){}\nstruct a{};\nenum a{b,c};\n", Eop{Declaration_list{{atoms.declaration,
                Eop{Declaration{atoms.structure}}, Eop{Declaration{atoms.enumeration}}}}}},
            {"void a(){}\n \tstruct a{};\r\n", Eop{Declaration_list{{atoms.declaration, Eop{Declaration{atoms.structure}}}}}},
            {"not_a_declaration", Eop{Declaration_list{{}}}, "not_a_declaration"},
            {"void a(){}", Eop{Declaration_list{{atoms.declaration}}}},
            {"void a(){}\nstruct a{};", Eop{Declaration_list{{atoms.declaration, Eop{Declaration{atoms.structure}}}}}},
            {"void a(){}struct a{};", Eop{Declaration_list{{atoms.declaration, Eop{Declaration{atoms.structure}}}}}}
        }, {}};
}

bool grammar_tests(bool json_only)
{
    GrammarAtoms const atoms;
    std::vector<GrammarGroup> groups;
    for (auto factory : {
        grammar_identifier,
        grammar_literal,
        grammar_boolean,
        grammar_integer,
        grammar_real,
        grammar_comment,
        grammar_basic_type,
        grammar_expression,
        grammar_conjunction,
        grammar_equality,
        grammar_relational,
        grammar_additive,
        grammar_multiplicative,
        grammar_prefix,
        grammar_postfix,
        grammar_typename,
        grammar_primary,
        grammar_expression_list,
        grammar_enumeration,
        grammar_identifier_list,
        grammar_structure,
        grammar_structure_name,
        grammar_structure_body,
        grammar_member,
        grammar_data_member,
        grammar_constructor,
        grammar_destructor,
        grammar_assign,
        grammar_apply,
        grammar_index,
        grammar_initializer_list,
        grammar_initializer,
        grammar_procedure,
        grammar_procedure_name,
        grammar_operator,
        grammar_parameter_list,
        grammar_parameter,
        grammar_body,
        grammar_statement,
        grammar_simple_statement,
        grammar_assignment,
        grammar_construction,
        grammar_initialization,
        grammar_control_statement,
        grammar_return,
        grammar_conditional,
        grammar_switch,
        grammar_case,
        grammar_while,
        grammar_do,
        grammar_compound,
        grammar_break,
        grammar_goto,
        grammar_typedef,
        grammar_template,
        grammar_specialization,
        grammar_template_decl,
        grammar_constraint,
        grammar_template_name,
        grammar_additive_list,
        grammar_declaration,
        grammar_declaration_list
    }) {
        groups.push_back(factory(atoms));
    }

    std::size_t failures{};
    std::size_t case_count{};
    for (auto const& group : groups) {
        auto const previous = failures;
        for (auto const& test : group.cases) {
            ++case_count;
            auto const parsed = group.parser(test.input);
            if (!parsed || parsed->second != test.remainder || fmt(parsed->first) != fmt(test.expected) ||
                json(parsed->first) != json(test.expected)) {
                ++failures;
                std::cerr << "GRAMMAR " << group.name << ": " << test.input << "\nExpected: " <<
                    fmt(test.expected) << " [remainder " << test.remainder << "]\nActual: " <<
                    (parsed ? fmt(parsed->first) : "<rejected>") << " [remainder " <<
                    (parsed ? parsed->second : std::string_view{}) << "]\n";
            } else {
                std::string const formatted = fmt(parsed->first);
                auto const reparsed = token(group.parser)(formatted);
                if (!reparsed || !reparsed->second.empty() || (!group.comment &&
                    (fmt(reparsed->first) != fmt(parsed->first) || json(reparsed->first) != json(parsed->first)))) {
                    ++failures;
                    std::cerr << "ROUNDTRIP " << group.name << ": " << test.input <<
                        "\nFormatted: " << fmt(parsed->first) << '\n';
                }
                if (test.remainder.empty()) {
                    std::string const marked = std::string(test.input) + '@';
                    auto const with_remainder = group.parser(marked);
                    if (!with_remainder || with_remainder->second != "@" ||
                        fmt(with_remainder->first) != fmt(test.expected) ||
                        json(with_remainder->first) != json(test.expected)) {
                        ++failures;
                        std::cerr << "REMAINDER " << group.name << ": " << test.input << '\n';
                    }
                }
                // Comment JSON contains an unescaped line break.
                if (json_only && !group.comment) {
                    std::cout << json(parsed->first) << '\n';
                }
            }
        }
        for (auto const input : group.rejected) {
            ++case_count;
            auto const parsed = group.parser(input);
            if (parsed && (group.reject_prefix || parsed->second.empty())) {
                ++failures;
                std::cerr << "REJECTION " << group.name << ": accepted " << input << '\n';
            }
        }
        if (!json_only) {
            std::cout << "Grammar " << group.name << ": " << group.cases.size() << " positive, " <<
                group.rejected.size() << " negative, " << failures - previous << " failures\n";
        }
    }
    if (!json_only) {
        std::cout << groups.size() << " production groups, " << case_count << " grammar cases, " <<
            failures << " failures\n";
    }
    return failures == 0;
}

bool parser_stress_tests(bool json_only)
{
    bool passed = !eop_expression(std::string(20, '(') + "a");
    std::string comparisons;
    for (int i = 0; i < 20; ++i) {
        comparisons += "a < (";
    }
    comparisons += "b > z" + std::string(20, ')');
    std::string arguments = "g(";
    for (int i = 0; i < 200; ++i) {
        arguments += "a < b, ";
    }
    arguments += "c > 1)";
    for (auto const& input : {comparisons, arguments}) {
        auto const parsed = eop_expression(input);
        if (parsed && parsed->second.empty()) {
            std::string const tree = json(parsed->first);
            std::string const text = fmt(parsed->first);
            auto const reparsed = eop_expression(text);
            if (text != input || tree.find("\"type\":\"template_name\"") != std::string::npos ||
                !reparsed || !reparsed->second.empty() || json(reparsed->first) != tree) {
                passed = false;
            }
        } else {
            passed = false;
        }
    }
    if (!passed) {
        std::cerr << "Unclosed parentheses, nested comparisons, or 200-argument parsing regression\n";
    }
    if (!json_only) {
        std::cout << "3 parser stress cases, " << (passed ? "passed" : "failed") << '\n';
    }
    return passed;
}

bool comment_removal_tests()
{
    bool passed = true;
    for (auto const& [input, expected] : std::vector<std::pair<std::string, std::string>>{
        {"", ""}, {"x / y", "x / y"}, {"// last", " "},
        {"int// c\nf(int x)", "int \nf(int x)"},
        {"a// c\r\nb// d\rc// e\nd", "a \r\nb \rc \nd"},
        {"x;// last", "x; "}, {"/* unchanged */", "/* unchanged */"},
        {"a// continued\\\nb", "a \nb"}
    }) {
        passed = remove_comments(input) == expected && passed;
    }
    std::string const input = remove_comments("// lead\nint// type\nf(int x){return x / 2;}// tail");
    auto const parsed = token(eop_declaration)(input);
    auto const expected = eop_declaration("int f(int x){return x / 2;}");
    if (!parsed || !parsed->second.empty() || !expected || json(parsed->first) != json(expected->first)) {
        passed = false;
    }
    if (!passed) {
        std::cerr << "Comment removal or uncommented procedure parsing regression\n";
    }
    return passed;
}

bool source_completion_tests()
{
    bool passed = true;
    for (auto const& [source, expected] : std::vector<std::pair<std::string, bool>>{
        {"template<typename T>\nrequires(Regular(T))\nT f(T x){return x;}", true},
        {"struct s{\nint x;\n};", true},
        {"void f(){// } ; ]\n", false},
        {"void f(){}// ( [ {", true},
        {"void f(){x(a);", false},
        {"void f(){x[a;}", false},
        {"int f()", false},
        {"}", true}
    }) {
        passed = source_complete(source) == expected && passed;
    }
    for (auto const& [source, expected] : std::vector<std::pair<std::string, bool>>{
        {"q\n", true},
        {"?\n", true},
        {"f\n", true},
        {"j\n", true},
        {"p\n", true},
        {"void g(){\nf\n", false},
        {"void g(){\n\n", false},
        {"void g(){\n\n\n", true},
        {"void g(){}\n", true},
        {"", false}
    }) {
        passed = entry_finished(source) == expected && passed;
    }
    if (!passed) {
        std::cerr << "Source completeness regression\n";
    }
    return passed;
}

bool parse_position_tests()
{
    bool passed = true;
    auto const partial = sequence([](char a, char){ return a; }, symbol('a'), symbol('b'));
    auto const repeated = repeat(partial)("abac");
    auto const optional = maybe(partial)("ac");
    if (!repeated || repeated->second != "ac" || repeated.position("abac") != "c" ||
        !optional || optional->first || optional.position("ac") != "c") {
        passed = false;
        std::cerr << "Repeated or optional parser lost a swallowed failure\n";
    }
    for (auto const& [source, line, column] : std::vector<std::tuple<std::string, std::size_t, std::size_t>>{
        {"int f(int x){\n    return x + ;\n}", 2, 16},
        {"int f(int x){return x\n\n\n", 1, 22},
        {"int f(){int while = 3;}", 1, 13},
        {"int while = 3;", 1, 5},
        {"void f(){x = a ! b;}", 1, 16},
        {"bool operator<=(int x, int y){return true;}", 1, 14},
        {"void f(){--x;}", 1, 10},
        {"int f(){int y=*c;}", 1, 15},
        {"int f(){x = a*&b;}", 1, 15},
        {"void f(){pair<T, U*> x;}", 1, 20},
        {"int f(){return 99999999999;}", 1, 16},
        {"int f(){x = .;}", 1, 13},
        {"@;", 1, 1},
        {"void f(){} @", 1, 12},
        {"int f(int x){// comment }\n    return x + ; // unchanged\n}", 2, 16},
        {"int f(int x){\n\treturn x + ;\n}", 2, 13},
        {"int f(int x){\r\n    return x + ;\r\n}", 2, 16}
    }) {
        auto const clean = remove_comments(source);
        auto const result = token(eop_declaration)(clean);
        auto const position = parse_position(source, clean, result.position(clean));
        if ((result && result->second.empty()) || position.line != line || position.column != column) {
            passed = false;
            std::cerr << "Wrong parse position: " << line << ':' << column << '\n' <<
                parse_error(source, clean, result.position(clean)) << '\n';
        }
        if (source.find("\treturn") != std::string::npos && !position.caret.starts_with('\t')) {
            passed = false;
            std::cerr << "Caret lost tab indentation\n";
        }
        if (source.find("// unchanged") != std::string::npos &&
            position.source_line != "    return x + ; // unchanged") {
            passed = false;
            std::cerr << "Diagnostic lost original comment\n";
        }
    }
    return passed;
}

bool file_option_tests()
{
    bool passed = true;
    for (auto const& [arguments, valid] : std::vector<std::pair<std::vector<std::string_view>, bool>>{
        {{}, false}, {{"-h"}, true}, {{"a.h"}, true},
        {{"-f", "-j", "-p", "a.h", "b.h"}, true},
        {{"-j", "-o", "out.json", "a.h"}, true},
        {{"-unknown", "a.h"}, false}, {{"-o"}, false},
        {{"-p", "a.h"}, false}, {{"-o", "out", "a.h"}, false},
        {{"-f", "-j", "-o", "out", "a.h"}, false},
        {{"-j", "-o", "out", "a.h", "b.h"}, false}
    }) {
        passed = file_options(arguments).error.empty() == valid && passed;
    }
    passed = output_name("dir/a.h", false) == std::filesystem::path{"dir/a.fmt.h"} &&
        output_name("a", false) == std::filesystem::path{"a.fmt"} &&
        output_name("dir/a.h", true) == std::filesystem::path{"dir/a.h.json"} && passed;
    auto const folder = std::filesystem::temp_directory_path() /
        ("eop-file-tests-" + std::to_string(std::chrono::steady_clock::now().time_since_epoch().count()));
    std::filesystem::create_directory(folder);
    auto const good = folder / "good.h";
    auto const bad = folder / "bad.h";
    std::ofstream{good} << "int f(int x){return x;}";
    std::ofstream{bad} << "\n// leading comment\nint f(){return +;}";
    auto options = file_options({"-f", "placeholder"});
    options.inputs = {bad.string(), good.string()};
    std::ostringstream output;
    std::ostringstream errors;
    passed = process_files(options, output, errors) == 1 &&
        output.str().find(good.string()) != std::string::npos &&
        errors.str().find("line 3, column") != std::string::npos &&
        !std::filesystem::exists(output_name(bad, false)) &&
        std::filesystem::exists(output_name(good, false)) && passed;
    options.inputs = {folder.string(), good.string()};
    passed = process_files(options, output, errors) == 1 &&
        errors.str().find(folder.string() + ": Cannot read input file") != std::string::npos &&
        output.str().find(good.string()) != std::string::npos && passed;
    options.inputs = {good.string()};
    options.output = (folder / "." / "good.h").string();
    passed = process_files(options, output, errors) == 1 &&
        errors.str().find("Refusing to overwrite") != std::string::npos && passed;
    std::ifstream original{good};
    std::string const text{std::istreambuf_iterator<char>{original}, {}};
    passed = text == "int f(int x){return x;}" && passed;
    original.close();
    std::filesystem::remove(output_name(good, false));
    std::filesystem::remove(good);
    std::filesystem::remove(bad);
    std::filesystem::remove(folder);
    if (!passed) {
        std::cerr << "File options regression\n";
    }
    return passed;
}

int main(int argc, char** argv)
{
    bool const json_only = argc == 2 && std::string_view(argv[1]) == "--json";
    Regression const cases[] = {
        {"if (a && true) b;", "if (a && true) b;"},
        {"if (true && a) b;", "if (a) b;"},
        {"if (a || false) b;", "if (a || false) b;"},
        {"if (false || a) b;", "if (a) b;"},
        {"if (1 && a) b;", "if (1 && a) b;"},
        {"x = (a + b) * c;", "x = (a + b) * c;"},
        {"x = a - (b - c);", "x = a - (b - c);"},
        {"x = 6 / 2;", "x = 3;"},
        {"x = 7 % 0;", "x = 7 % 0;"},
        {"x = -1 + 2;", "x = 1;"},
        {"x = -1 < 0;", "x = true;"},
        {"if (!true) a; else b;", "b;"},
        {"x = a - 2 + 3;", "x = a - 2 + 3;"},
        {"x = a / 2 * 3;", "x = a / 2 * 3;"},
        {"x = a + 2 + 3;", "x = a + 2 + 3;"},
        {"x = 1 == 1 == false;", "x = false;"},
        {"x = a == 1 == 1;", "x = a == 1 == 1;"},
        {"x = 1 < 2 < 1;", "x = false;"},
        {"x = a < 1 < 2;", "x = a < 1 < 2;"},
        {"l: a = 1; goto l;", "l: a = 1; goto l;"},
        {"if (a) while (false) b; c = 1;", "if (a) {} c = 1;"},
        {"return;", "return;"},
        {"x = 2147483647 + 1;", "x = 2147483647 + 1;"},
        {"x = -2147483647 - 2;", "x = -2147483647 - 2;"},
        {"x = 2147483647 * 2;", "x = 2147483647 * 2;"},
        {"x = (-2147483647 - 1) / -1;", "x = (-2147483647 - 1) / -1;"},
        {"x = (-2147483647 - 1) % -1;", "x = (-2147483647 - 1) % -1;"},
        {"x = -(-2147483647 - 1);", "x = -(-2147483647 - 1);"},
        {"x = 1.0 / 0.0;", "x = 1.0 / 0.0;"},
        {"x = !5;", "x = !5;"},
        {"if (g() || true) b;", "if (g() || true) b;"},
        {"if (g() && false) b;", "if (g() && false) b;"},
        {"goto l; if (false) {l: a;} b;", "goto l; if (false) {l: a;} b;"},
        {"interval;", "interval;"},
        {"interval = 1;", "interval = 1;"},
        {"doubled = 1;", "doubled = 1;"},
        {"true_value = 1;", "true_value = 1;"},
        {"if (a) b; elsewhere = 1;", "if (a) b; elsewhere = 1;"},
        {"domain = 1;", "domain = 1;"},
        {"constant = 1;", "constant = 1;"},
        {"do{ a; } while (b);", "do {a;} while (b);"},
        {"return(x);", "return x;"},
        {"x = 1.;", "x = 1.0;"},
        {"x = .5;", "x = 0.5;"},
        {"x = 1.5;", "x = 1.5;"},
        {"x = 1.05;", "x = 1.05;"},
        {"x = 0.001;", "x = 0.001;"},
        {"if (true) a; else b;", "a;"},
        {"if (false) a; else b;", "b;"},
        {"if (1) a; else b;", "a;"},
        {"if (0) a; else b;", "b;"},
        {"if (1.5) a; else b;", "a;"},
        {"if (0.0) a; else b;", "b;"},
        {"if (false) a;", ""},
        {"while (false) a;", ""},
        {"while (0) a;", ""},
        {"while (true) a;", "while (true) a;"},
        {"do a; while (false);", "do a; while (false);"},
        {"if (false) {l: a;} else b;", "if (false) {l: a;} else b;"},
        {"if (true) a; else {while (b) {l: c;}}", "if (true) a; else {while (b) {l: c;}}"},
        {"while (false) {if (a) {l: b;}}", "while (false) {if (a) {l: b;}}"},
        {"if (a) if (false) b; c;", "if (a) {} c;"},
        {"if (a) b; else if (false) c; d;", "if (a) b; else {} d;"},
        {"while (a) if (false) b; c;", "while (a) {} c;"},
        {"do if (false) a; while (b);", "do {} while (b);"},
        {"l: if (false) a; goto l;", "l: {} goto l;"},
        {"l: if (true) a; else b; goto l;", "l: a; goto l;"},
        {"if (true) int x; x = 1;", "{int x;} x = 1;"},
        {"if (false) a; else int x; x = 1;", "{int x;} x = 1;"},
        {"if (true) typedef int T; T x;", "{typedef int T;} T x;"},
        {"if (false) a; else typedef int T; T x;", "{typedef int T;} T x;"},
        {"l: while (false) a; goto l;", "l: {} goto l;"},
        {"if (a) if (true) if (b) c; else d; else e;", "if (a) {if (b) c; else d;}"},
        {"if (a) if (true) if (b) c; else d; else e; else f;", "if (a) {if (b) c; else d;} else f;"},
        {"x = 1.5 + 1;", "x = 2.5;"},
        {"x = 1 - 1.5;", "x = -0.5;"},
        {"x = 1.5 * 2;", "x = 3.0;"},
        {"x = 1 / 2.0;", "x = 0.5;"},
        {"x = -1.5 + 1;", "x = -0.5;"},
        {"x = 1 / 3.0;", "x = 0.3333333333333333;"},
        {"x = 1.5 / 0;", "x = 1.5 / 0;"},
        {"x = (a);", "x = a;"},
        {"x = (1 + 2) * a;", "x = 3 * a;"},
        {"x = -(-1);", "x = 1;"},
        {"x = -(a + b);", "x = -(a + b);"},
        {"x = 3.14159265358979;", "x = 3.14159265358979;"},
        {"x = 0.0000001;", "x = 0.0000001;"},
        {"while (a) { }", "while (a) {}"},
        {"if (a) { }", "if (a) {}"},
        {"switch (a) { }", "switch (a) {}"},
        {"g(a)(a);", "g(a)(a);"},
        {"a.b(c)[d];", "a.b(c)[d];"},
        {"x = (1).y;", "x = (1).y;"},
        {"x = (1 + 2).y;", "x = (3).y;"},
        {"x = -(1).y;", "x = -(1).y;"},
        {"x = (1)(a);", "x = 1(a);"},
        {"x = (1)[a];", "x = 1[a];"},
        {"x = (1.5).y;", "x = 1.5.y;"},
        {"x = (a).y;", "x = a.y;"},
        {"pair<int> x;", "pair<int> x;"},
        {"pair<int, int> x;", "pair<int, int> x;"},
        {"pair<pair<int>> x;", "pair<pair<int>> x;"},
        {"pair<pair<int> > x;", "pair<pair<int>> x;"},
        {"pair<T>& x = y;", "pair<T>& x = y;"},
        {"x = g<T>(a);", "x = g<T>(a);"},
        {"return pair<T>(a);", "return pair<T>(a);"},
        {"return pair<T, U>(a, b);", "return pair<T, U>(a, b);"},
        {"typedef pair<T> t;", "typedef pair<T> t;"},
        {"s<(a > b)> x;", "s<(a > b)> x;"},
        {"x = a < b;", "x = a < b;"},
        {"x = a < b > c;", "x = a < b > c;"},
        {"x = a < b >= c;", "x = a < b >= c;"},
        {"x = a < b && c > (d);", "x = a < b && c > d;"},
        {"g(a < b, c > d);", "g(a < b, c > d);"},
        {"g(a < b, c > -d);", "g(a < b, c > -d);"},
        {"g(a < b, c > !d);", "g(a < b, c > !d);"},
        {"g(a < b, c > 1);", "g(a < b, c > 1);"},
        {"g(a < b, c > .5);", "g(a < b, c > 0.5);"},
        {"x = (a < b) > (c);", "x = (a < b) > c;"},
        {"a < b > c;", "a<b> c;"},
        {"g(a < b, c > (d));", "g(a<b, c>(d));"},
        {"g((a < b), c > (d));", "g((a < b), c > d);"},
        {"g((a < b), c > (d + e) * f);", "g((a < b), c > (d + e) * f);"},
        {"x = a + b - c * d / e % f < g <= h == i != j;", "x = a + b - c * d / e % f < g <= h == i != j;"}
    };
    bool passed = true;
    for (auto const& test : cases) {
        std::string const input = "void f() { " + std::string(test.statement) + " }";
        auto const parsed = eop_declaration(input);
        if (parsed && parsed->second.empty()) {
            Eval eval;
            auto const pruned = prune(parsed->first, eval);
            std::string const output = fmt(pruned);
            auto const reparsed = eop_declaration(output);
            std::string const expected = "void f(){" + std::string(test.expected) + "}";
            if (output != expected || !reparsed || !reparsed->second.empty()) {
                passed = false;
                std::cerr << input << "\nExpected: " << expected << "\nActual:   " << output << '\n';
            }
            if (reparsed && input.find_first_of("<>") != std::string::npos) {
                Eval second_eval;
                if (json(prune(reparsed->first, second_eval)) != json(pruned)) {
                    passed = false;
                    std::cerr << "Pruned tree did not round-trip: " << output << '\n';
                }
            }
            if (json_only) {
                std::cout << json(parsed->first) << '\n' << json(pruned) << '\n';
            } else {
                std::cout << fmt(parsed->first) << " -> " << output << '\n';
            }
        } else {
            passed = false;
            std::cerr << "Could not parse: " << input << '\n';
        }
    }
    for (auto const input : {"if", "bool", "int", "double", "true", "false", "break", "void", "return", "do"}) {
        if (eop_identifier(input)) {
            passed = false;
            std::cerr << "Reserved identifier accepted: " << input << '\n';
        }
    }
    for (auto const input : {"ifx", "int2", "true_", "breakfast", "voided", "do0", "operator_name"}) {
        auto const parsed = eop_identifier(input);
        if (!parsed || !parsed->second.empty()) {
            passed = false;
            std::cerr << "Identifier rejected: " << input << '\n';
        }
    }
    auto const precise = eop_real("3.14159265358979");
    if (!precise || !precise->second.empty() || fmt(precise->first) != "3.14159265358979" ||
        eop_integer("99999999999") || eop_real(std::string(400, '9') + ".5") ||
        eop_integer(std::string(10000, '9')) || eop_real(std::string(10000, '9') + ".5") ||
        !eop_operator("operator==")) {
        passed = false;
        std::cerr << "Numeric conversion or operator keyword regression\n";
    }
    for (auto const& [input, expected] : std::vector<std::pair<std::string, double>>{
        {"1.05", 1.05}, {"0.001", 0.001}, {"3.14159265358979", 3.14159265358979}
    }) {
        auto const parsed = eop_real(input);
        Eval literal;
        if (parsed) {
            prune(parsed->first, literal);
        }
        if (!parsed || !parsed->second.empty() || literal.real_literal != expected) {
            passed = false;
            std::cerr << "Incorrect decimal value: " << input << '\n';
        }
    }
    for (double const value : {0.0, -0.0, 1.0, -1.0, 3.14159265358979, 0.0000001,
        std::numeric_limits<double>::max(), std::numeric_limits<double>::lowest(),
        std::numeric_limits<double>::min(), std::numeric_limits<double>::denorm_min()}) {
        std::string const text = fmt(Real{value});
        auto const parsed = eop_expression(text);
        Eval literal;
        if (parsed) {
            prune(parsed->first, literal);
        }
        if (!parsed || !parsed->second.empty() || !literal.real_literal || *literal.real_literal != value ||
            std::signbit(*literal.real_literal) != std::signbit(value) || text.find('.') == std::string::npos ||
            text.find_first_of("eE") != std::string::npos) {
            passed = false;
            std::cerr << "Real formatting did not round-trip: " << text << '\n';
        }
        if (json_only) {
            std::cout << json(Real{value}) << '\n';
        }
    }
    for (auto const input : {"void f() { }", "struct s { };", "struct s{T& x;};",
        "struct s{const T& x;};", "struct s{pointer(T) x;};",
        "struct s{T& operator[](int i){return x;}};",
        "struct s{pointer(T) operator()(int i){return x;}};",
        "struct s{s(){} ~s(){} void operator=(s& other){} typedef T U; T x;};",
        "void f(pair<T, U> x){a;}", "void f(const pair<T>& x){a;}",
        "pair<T> f(){a;}", "struct s{pair<T> x;};",
        "struct s{pair<T>& operator[](int i){return x;} pair<T> operator()(int i){return x;}};",
        "template <typename T> struct s{s<T> x;};",
        "template <> struct s<T>{};",
        "bool operator<(T a, T b){return a < b;}"}) {
        auto const parsed = eop_declaration(input);
        if (parsed && parsed->second.empty()) {
            std::string const text = fmt(parsed->first);
            auto const reparsed = eop_declaration(text);
            if (!reparsed || !reparsed->second.empty() || json(reparsed->first) != json(parsed->first)) {
                passed = false;
                std::cerr << "Declaration AST did not round-trip: " << text << '\n';
            }
            if (json_only) {
                std::cout << json(parsed->first) << '\n';
            } else {
                std::cout << input << " -> " << text << '\n';
            }
        } else {
            passed = false;
            std::cerr << "Declaration rejected: " << input << '\n';
        }
    }
    auto const do_statement = eop_do("do a; while (b);");
    if (!do_statement || !do_statement->second.empty() ||
        !json(do_statement->first).starts_with("{\"type\":\"do\",")) {
        passed = false;
        std::cerr << "Do statement has the wrong JSON type\n";
    }
    for (auto const input : {"struct s{void operator()(){}};",
        "struct s{void operator()(int n){return;}};"}) {
        auto const parsed = eop_declaration(input);
        if (parsed && parsed->second.empty()) {
            std::string const text = fmt(parsed->first);
            auto const reparsed = eop_declaration(text);
            Eval eval;
            std::string const pruned = fmt(prune(parsed->first, eval));
            auto const repruned = eop_declaration(pruned);
            if (text.find("void operator()(") == std::string::npos ||
                json(parsed->first).find("\"type\":\"apply\",\"value\":{\"type\":null,") == std::string::npos ||
                !reparsed || !reparsed->second.empty() || json(reparsed->first) != json(parsed->first) ||
                pruned.find("void operator()(") == std::string::npos || !repruned || !repruned->second.empty()) {
                passed = false;
                std::cerr << "Void apply declaration or pruning did not round-trip: " << input << '\n';
            }
            if (json_only) {
                std::cout << json(parsed->first) << '\n';
            }
        } else {
            passed = false;
            std::cerr << "Void apply declaration rejected: " << input << '\n';
        }
    }
    if (json_only) {
        std::cout << json(std::vector<Eop>{}) << '\n' <<
            json(std::vector<Eop>{Eop{Integer{1}}, Eop{Integer{2}}}) << '\n';
    }
    for (auto const& [input, templates] : std::vector<std::pair<std::string, std::size_t>>{
        {"pair<int> x;", 1}, {"pair<pair<int>> x;", 2}, {"pair<T>& x = y;", 1},
        {"return pair<T, U>(a, b);", 1}, {"x = g<T>(a);", 1}, {"a < b > c;", 1},
        {"g(a < b, c > (d));", 1}, {"g((a < b), c > (d));", 0},
        {"g(a < b, c > -d);", 0}, {"g(a < b, c > !d);", 0},
        {"g(a < b, c > 1);", 0}, {"g(a < b, c > .5);", 0},
        {"g(a < b, c > keyword);", 0}, {"x = a < b >= c;", 0},
        {"x = a < b > c;", 0}, {"x = a < b;", 0},
        {"x = a < b && c > (d);", 0}, {"x = (a < b) > (c);", 0},
        {"x = g<T>.member;", 1}, {"x = g<T> != a;", 1}
    }) {
        auto const parsed = eop_statement(input);
        std::size_t count{};
        if (parsed) {
            std::string const tree = json(parsed->first);
            for (auto pos = tree.find("\"type\":\"template_name\""); pos != std::string::npos;
                pos = tree.find("\"type\":\"template_name\"", pos + 1)) {
                ++count;
            }
        }
        if (!parsed || !parsed->second.empty() || count != templates) {
            passed = false;
            std::cerr << "Wrong template interpretation: " << input << " (expected " << templates <<
                ", actual " << count << ")\n";
        }
    }
    Eop const pair_int{Template_name{Eop{Identifier{"pair"}},
        Eop{Additive_list{expected_additive(Eop{Basic_type{Basic_type::Type::int_v}}), {}}}}};
    Eop const pair_tu{Template_name{Eop{Identifier{"pair"}},
        Eop{Additive_list{expected_additive(Eop{Identifier{"T"}}), {expected_additive(Eop{Identifier{"U"}})}}}}};
    for (auto const& [parser, input, expected] : std::vector<
        std::tuple<Parsed_t<Eop> (*)(std::string_view), std::string_view, Eop>>{
        {eop_template_name, "pair<int>", pair_int},
        {eop_primary, "pair<int>", Eop{Primary{pair_int, false}}},
        {eop_expression, "pair<int>", expected_expression(pair_int)},
        {eop_construction, "pair<int> x;", Eop{Construction{expected_expression(pair_int), Eop{Identifier{"x"}}, {}}}},
        {eop_parameter_list, "pair<T, U> x", Eop{Parameter_list{
            Eop{Parameter{expected_expression(pair_tu), Eop{Identifier{"x"}}}}, {}}}}
    }) {
        auto const parsed = parser(input);
        if (!parsed || !parsed->second.empty() || json(parsed->first) != json(expected)) {
            passed = false;
            std::cerr << "Wrong template AST: " << input << '\n';
        }
    }
    auto const prototype = eop_declaration("void f();");
    if (prototype) {
        Eval prototype_eval;
        auto const output = fmt(prune(prototype->first, prototype_eval));
        auto const reparsed = eop_declaration(output);
        if (output != "void f();" || !reparsed || !reparsed->second.empty()) {
            passed = false;
            std::cerr << "Pruned prototype lost its semicolon: " << output << '\n';
        }
    } else {
        passed = false;
    }
    Eval eval;
    auto const min = Eop{Integer{std::numeric_limits<int>::min()}};
    auto const negate_min = prune(Eop{Prefix{{Prefix::Type::neg_v, min}}}, eval);
    if (eval.integer_literal || fmt(negate_min) != "--2147483648") {
        passed = false;
        std::cerr << "Negating INT_MIN was folded\n";
    }
    for (auto const op : {Multiplicative::Type::quot_v, Multiplicative::Type::rem_v}) {
        auto const result = prune(Eop{Multiplicative{min, {{op, Eop{Integer{-1}}}}}}, eval);
        if (eval.integer_literal || fmt(result).empty()) {
            passed = false;
            std::cerr << "INT_MIN/-1 or INT_MIN%-1 was folded\n";
        }
    }
    auto const overflow_real = prune(Eop{Additive{
        Eop{Real{std::numeric_limits<double>::max()}},
        {{Additive::Type::plus_v, Eop{Real{std::numeric_limits<double>::max()}}}}
    }}, eval);
    if (eval.real_literal || fmt(overflow_real).empty()) {
        passed = false;
        std::cerr << "Non-finite real arithmetic was folded\n";
    }
    passed = file_option_tests() && passed;
    passed = parse_position_tests() && passed;
    passed = source_completion_tests() && passed;
    passed = comment_removal_tests() && passed;
    passed = parser_stress_tests(json_only) && passed;
    passed = grammar_tests(json_only) && passed;
    if (passed) {
        return 0;
    } else {
        return 1;
    }
}
