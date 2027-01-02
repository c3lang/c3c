// Copyright (c) 2020-2025 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include <math.h>

#include "compiler_internal.h"
#include "parser_internal.h"

typedef Expr *(*ParseFn)(ParseContext *context, Expr *, SourceLoc *lhs_span);
static Expr *parse_subscript_expr(ParseContext *c, Expr *left, SourceLoc *lhs_span);
static Expr *parse_initializer_list(ParseContext *c, Expr *left, SourceLoc *lhs_span);
static Expr *parse_integer_expr(ParseContext *c, bool negated);

typedef struct
{
	ParseFn prefix;
	ParseFn infix;
	Precedence prec;
} ParseRule;

extern ParseRule rules[TOKEN_EOF + 1];

bool parse_current_is_expr(ParseContext *c)
{
	return rules[c->tok].prefix != NULL;
}

/**
 * maybe_range ::= range | ('^'? INTEGER)
 * range ::= dot_range | colon_range
 * dot_range ::= ('^'? INTEGER)? .. ('^'? INTEGER)?
 * colon_range ::= ('^'? INTEGER)? : ('^'? INTEGER)?
 */
static bool parse_range(ParseContext *c, Range *range)
{
	SourceLoc start = c->span;
	// Insert zero if missing
	if (tok_is(c, TOKEN_DOTDOT) || tok_is(c, TOKEN_COLON))
	{
		// ..123 and :123
		range->start_from_end = false;
		range->start = exprid(expr_new_const_int(make_loc(c->span), type_uint, 0));
	}
	else
	{
		// Parse ^123 and 123
		range->start_from_end = try_consume(c, TOKEN_BIT_XOR);
		ASSIGN_EXPRID_OR_RET(range->start, parse_expr(c), false);
	}
	// Check if .. or :
	bool is_len_range = range->is_len = try_consume(c, TOKEN_COLON);
	if (!is_len_range && !try_consume(c, TOKEN_DOTDOT))
	{
		// Otherwise this is a single element
		range->range_type = RANGE_SINGLE_ELEMENT;
		return true;
	}
	// Is there an expression next?
	range->end_from_end = try_consume(c, TOKEN_BIT_XOR);
	if (range->end_from_end || parse_current_is_expr(c))
	{
		ASSIGN_EXPRID_OR_RET(range->end, parse_expr(c), false);
		return true;
	}

	// Otherwise we have [1..] or [3:]
	if (range->is_len)
	{
		SourceLoc loc = extend_loc_with_token(&start, &c->prev_span);
		print_error_at_loc(&loc, "Length-ranges using ':' may not elide the length.");
		return false;
	}

	range->end_from_end = false;
	range->end = 0;
	return true;
}
bool parse_generic_expr_list(ParseContext *c, Expr ***exprs_ref)
{
	advance_and_verify(c, TOKEN_LBRACE);
	if (try_consume(c, TOKEN_RBRACE)) return true;
	do
	{
		ASSIGN_EXPR_OR_RET(Expr *expr, parse_expr(c), false);
		vec_add(*exprs_ref, expr);
		if (!try_consume(c, TOKEN_COMMA))
		{
			CONSUME_OR_RET(TOKEN_RBRACE, false);
			return true;
		}
	} while (!try_consume(c, TOKEN_RBRACE));
	return true;
}


/**
 * rethrow_expr ::= call_expr '!'
 */
static Expr *parse_rethrow_expr(ParseContext *c, Expr *left_side, SourceLoc *lhs_start)
{
	ASSERT(expr_ok(left_side));
	advance_and_verify(c, TOKEN_BANG);
	Expr *expr = expr_new_loc(EXPR_RETHROW, lhs_start);
	expr->inner_expr = left_side;
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * Parse lhs [op] [rhs]
 * This will return lhs if no candidate is found.
 */
Expr *parse_precedence_with_left_side(ParseContext *c, Expr *left_side, SourceLoc *lhs_start, Precedence precedence)
{
	while (1)
	{
		TokenType tok = c->tok;
		Precedence token_precedence = rules[tok].prec;
		// See if the operator precedence is greater than the last, if so exit.
		// Note that if the token is not an operator then token_precedence = 0
		if (precedence > token_precedence) break;
		// LHS may be poison.
		if (!expr_ok(left_side)) return left_side;

		// Special rule to prevent = {}.
		if (tok == TOKEN_DOT && left_side->expr_kind == EXPR_INITIALIZER_LIST) break;

		// See if there is a rule for infix.
		ParseFn infix_rule = rules[tok].infix;
		// Otherwise we ran into a symbol that can't appear in this position.
		if (!infix_rule)
		{
			PRINT_ERROR_HERE("'%s' can't appear in this position, did you forget something before the operator?", token_type_to_string(tok));
			return poisoned_expr;
		}
		// The rule exists, so run it.
		left_side = infix_rule(c, left_side, lhs_start);
	}
	return left_side;
}

/**
 * Parse an expression in any position.
 */
static Expr *parse_precedence(ParseContext *c, Precedence precedence)
{
	SourceLoc lhs_start = c->span;
	// Get the rule for the previous token.
	ParseFn prefix_rule = rules[c->tok].prefix;
	// No prefix rule => either it's not an expression
	// or it is a token that can't be in a prefix position.
	if (!prefix_rule)
	{
		if (c->tok == TOKEN_TRY || c->tok == TOKEN_CATCH)
		{
			PRINT_ERROR_HERE("'%s' can only be used in if/while conditionals or defer, it cannot be used standalone.", token_type_to_string(c->tok));
			return poisoned_expr;
		}
		if (token_is_keyword(c->tok))
		{
			PRINT_ERROR_HERE("'%s' is a keyword and not an expression, it can't be used here.", token_type_to_string(c->tok));
			return poisoned_expr;
		}
		PRINT_ERROR_HERE("An expression was expected.");
		return poisoned_expr;
	}
	// Get the expression
	Expr *left_side = prefix_rule(c, NULL, 0);
	// Exit if it's an error.
	if (!expr_ok(left_side)) return left_side;
	// Now parse the (optional) right hand side.
	return parse_precedence_with_left_side(c, left_side, &lhs_start, precedence);
}


/*
 * Parse anything with higher precedence than && etc.
 */
static inline Expr *parse_try_chain_expr(ParseContext *c)
{
	return parse_precedence(c, PREC_RELATIONAL);
}

/**
 * catch_unwrap ::= CATCH (IDENT | type? IDENT '=' catch_chain) | catch_chain
 * catch_chain ::= parse_try_catch_rhs_expr (',' parse_try_catch_rhs_expr)*
 */
static inline Expr *parse_catch_unwrap(ParseContext *c)
{
	Expr *expr = expr_new(EXPR_CATCH_UNRESOLVED, make_loc(c->span));
	advance_and_verify(c, TOKEN_CATCH);
	Expr **exprs = NULL;

	// First, try parsing as single expression
	ASSIGN_EXPR_OR_RET(Expr *sub_expr, parse_try_chain_expr(c), poisoned_expr);

	// Check if we have a chain.
	if (try_consume(c, TOKEN_COMMA))
	{
		// Create the chain.
		vec_add(exprs, sub_expr);
		do
		{
			ASSIGN_EXPR_OR_RET(sub_expr, parse_try_chain_expr(c), poisoned_expr);
			vec_add(exprs, sub_expr);
		} while (try_consume(c, TOKEN_COMMA));
		// We're done.
		expr->unresolved_catch_expr.exprs = exprs;
		return expr;
	}

	// We don't have a chain, so it's either "fault f" or "f" or an expression.
	if (sub_expr->expr_kind == EXPR_TYPEINFO)
	{
		// Assign the type
		expr->unresolved_catch_expr.type = sub_expr->type_expr;
		// Assign the variable
		ASSIGN_EXPR_OR_RET(expr->unresolved_catch_expr.variable, parse_try_chain_expr(c), poisoned_expr);
	}
	else
	{
		// Here we assume it's either "f" or an expression.
		expr->unresolved_catch_expr.type = NULL;
		expr->unresolved_catch_expr.variable = sub_expr;
	}
	// If we don't have an '=', we check whether
	if (!try_consume(c, TOKEN_EQ))
	{
		// If we had "fault f", then we MUST have '='
		if (expr->unresolved_catch_expr.type)
		{
			PRINT_ERROR_HERE("Expected a '=' here.");
			return poisoned_expr;
		}
		// We just have `catch foo`, so we add the "variable" as an expression
		vec_add(expr->unresolved_catch_expr.exprs, expr->unresolved_catch_expr.variable);
		expr->unresolved_catch_expr.variable = NULL;
		RANGE_EXTEND_PREV(expr);
		return expr;
	}
	// After '=' we have a chain of expressions.
	do
	{
		ASSIGN_EXPR_OR_RET(sub_expr, parse_try_chain_expr(c), poisoned_expr);
		vec_add(exprs, sub_expr);
	} while (try_consume(c, TOKEN_COMMA));
	expr->unresolved_catch_expr.exprs = exprs;
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * try_unwrap ::= TRY ((type? IDENT '=' try_rhs_expr) | try_rhs_expr)
 */
static inline Expr *parse_try_unwrap(ParseContext *c)
{
	Expr *expr = EXPR_NEW_TOKEN(EXPR_TRY_UNRESOLVED);
	advance_and_verify(c, TOKEN_TRY);
	ASSIGN_EXPR_OR_RET(Expr *lhs, parse_try_chain_expr(c), poisoned_expr);
	if (lhs->expr_kind == EXPR_TYPEINFO)
	{
		expr->unresolved_try_expr.type = lhs->type_expr;
		ASSIGN_EXPR_OR_RET(expr->unresolved_try_expr.variable, parse_try_chain_expr(c), poisoned_expr);
	}
	else
	{
		expr->unresolved_try_expr.variable = lhs;
	}
	if (lhs->expr_kind == EXPR_TYPEINFO && expr->unresolved_try_expr.variable->expr_kind != EXPR_UNRESOLVED_IDENTIFIER)
	{
		RETURN_PRINT_ERROR_AT(poisoned_expr, expr->unresolved_try_expr.variable, "A new variable was expected.");
	}
	if (try_consume(c, TOKEN_EQ))
	{
		ASSIGN_EXPR_OR_RET(expr->unresolved_try_expr.init, parse_try_chain_expr(c), poisoned_expr);
	}
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * try_unwrap_chain ::= try_unwrap ('&&' (try_unwrap | try_chain_expr))*
 */
static inline Expr *parse_try_unwrap_chain(ParseContext *c)
{
	Expr **unwraps = NULL;
	ASSIGN_EXPR_OR_RET(Expr * first_unwrap , parse_try_unwrap(c), poisoned_expr);
	vec_add(unwraps, first_unwrap);
	while (try_consume(c, TOKEN_AND))
	{
		if (tok_is(c, TOKEN_TRY))
		{
			ASSIGN_EXPR_OR_RET(Expr * expr, parse_try_unwrap(c), poisoned_expr);
			vec_add(unwraps, expr);
			continue;
		}
		ASSIGN_EXPR_OR_RET(Expr * next_unwrap, parse_try_chain_expr(c), poisoned_expr);
		vec_add(unwraps, next_unwrap);
	}
	Expr *try_unwrap_chain = expr_new_expr(EXPR_TRY_UNWRAP_CHAIN, first_unwrap);
	try_unwrap_chain->try_unwrap_chain_expr = unwraps;
	RANGE_EXTEND_PREV(try_unwrap_chain);
	return try_unwrap_chain;
}

/**
 * cond_list ::= ((expr | decl-expr) COMMA)* (expr | decl-expr | try_unwrap_chain | catch_unwrap )
 *
 * @return bool
 */
Expr *parse_cond(ParseContext *c)
{
	Expr *decl_expr = EXPR_NEW_TOKEN(EXPR_COND);
	decl_expr->cond_expr = NULL;
	while (1)
	{
		if (tok_is(c, TOKEN_TRY))
		{
			ASSIGN_EXPR_OR_RET(Expr * try_unwrap, parse_try_unwrap_chain(c), poisoned_expr);
			vec_add(decl_expr->cond_expr, try_unwrap);
			if (tok_is(c, TOKEN_COMMA))
			{
				RETURN_PRINT_ERROR_AT(poisoned_expr, try_unwrap, "The 'try' must be placed last, can you change it?");
			}
			break;
		}
		if (tok_is(c, TOKEN_CATCH))
		{
			ASSIGN_EXPR_OR_RET(Expr* catch_unwrap, parse_catch_unwrap(c), poisoned_expr);
			vec_add(decl_expr->cond_expr, catch_unwrap);
			if (tok_is(c, TOKEN_COMMA))
			{
				RETURN_PRINT_ERROR_AT(poisoned_expr, catch_unwrap, "The 'catch' must be placed last, can you change it?");
			}
			break;
		}

		ASSIGN_EXPR_OR_RET(Expr * expr, parse_decl_or_expr(c), poisoned_expr);
		vec_add(decl_expr->cond_expr, expr);
		if (!try_consume(c, TOKEN_COMMA)) break;
	}
	RANGE_EXTEND_PREV(decl_expr);
	return decl_expr;
}


// These used to be explicitly inlined, but that seems to lead to confusing MSVC linker errors.
// They are probably still inlined by the compiler, though I haven't checked.
Expr* parse_expr(ParseContext *c)
{
	return parse_precedence(c, PREC_ASSIGNMENT);
}

Expr* parse_constant_expr(ParseContext *c)
{
	return parse_precedence(c, PREC_ASSIGNMENT + 1);
}

Expr *parse_type_or_identifier(ParseContext *c)
{
	return parse_precedence(c, PREC_PRIMARY);
}
/**
 * param_path ::= ('[' expr ']' | '.' IDENT)*
 *
 * @param c
 * @param path reference to the path to return
 * @return true if parsing succeeds, false otherwise.
 */
static bool parse_param_path(ParseContext *c, DesignatorElement ***path)
{
	*path = NULL;
	while (true)
	{
		if (tok_is(c, TOKEN_LBRACKET))
		{
			// Parse the inside of [ ]
			DesignatorElement *element = CALLOCS(DesignatorElement);
			element->kind = DESIGNATOR_ARRAY;
			advance_and_verify(c, TOKEN_LBRACKET);
			ASSIGN_EXPR_OR_RET(element->index_expr, parse_expr(c), false);

			// Possible range
			if (try_consume(c, TOKEN_DOTDOT))
			{
				ASSIGN_EXPR_OR_RET(element->index_end_expr, parse_expr(c), false);
				element->kind = DESIGNATOR_RANGE;
			}
			CONSUME_OR_RET(TOKEN_RBRACKET, false);
			// Include right bracket in the expr
			vec_add(*path, element);
			continue;
		}
		if (tok_is(c, TOKEN_DOT))
		{
			advance(c);
			DesignatorElement *element = CALLOCS(DesignatorElement);
			element->kind = DESIGNATOR_FIELD;
			ASSIGN_EXPR_OR_RET(element->field_expr, parse_precedence(c, PREC_PRIMARY), false);
			vec_add(*path, element);
			continue;
		}
		return true;
	}
}

/*
 * Parse a lambda "fn void() ..."
 */
static Expr *parse_lambda(ParseContext *c, Expr *left, SourceLoc *lhs_span UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");

	// Create the expr
	Expr *expr = EXPR_NEW_TOKEN(EXPR_LAMBDA);

	// Step past the "fn"
	advance_and_verify(c, TOKEN_FN);

	// Start generating a function
	Decl *func = decl_calloc();
	func->loc = make_loc(c->prev_span);
	func->decl_kind = DECL_FUNC;
	func->visibility = VISIBLE_LOCAL;
	func->func_decl.generated_lambda = NULL;
	func->unit = c->unit;
	vec_add(c->lambdas, func);
	TypeInfo *return_type = NULL;

	// Two possibilities: "fn ()" and "fn int()"
	// Handle the typed version:
	if (!tok_is(c, TOKEN_LPAREN))
	{
		ASSIGN_TYPE_OR_RET(return_type, parse_optional_type(c), poisoned_expr);
	}

	// Start parsing the argument list
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	Decl **decls = NULL;
	Variadic variadic = VARIADIC_NONE;
	int vararg_index = -1;

	// Parse parameters
	if (!parse_parameters(c, &decls, &variadic, &vararg_index, PARAM_PARSE_LAMBDA)) return poisoned_expr;
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);

	// Construct the signature
	Signature *sig = &func->func_decl.signature;
	sig->vararg_index = vararg_index < 0 ? vec_size(decls) : vararg_index;
	sig->params = decls;
	sig->rtype = return_type ? type_infoid(return_type) : 0;
	sig->variadic = variadic;

	// Parse any attributes
	if (!parse_attributes(c, &func->attributes, NULL, NULL, NULL, "on lambda declarations", NULL, NULL)) return poisoned_expr;
	RANGE_EXTEND_PREV(func);

	// We either have short or regular bodies
	if (tok_is(c, TOKEN_IMPLIES))
	{
		// =>
		ASSIGN_ASTID_OR_RET(func->func_decl.body, parse_short_body(c, func, true), poisoned_expr);
	}
	else if (tok_is(c, TOKEN_LBRACE))
	{
		// { }
		ASSIGN_ASTID_OR_RET(func->func_decl.body, parse_compound_stmt(c), poisoned_expr);
	}
	else
	{
		// Something else
		PRINT_ERROR_HERE("Expected the beginning of a block or a short statement.");
		return poisoned_expr;
	}
	expr->lambda_expr = func;
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * vasplat ::= ...$vaarg ('[' range_expr ']')?
 */
static Expr *parse_vasplat(ParseContext *c)
{
	Expr *expr = EXPR_NEW_TOKEN(EXPR_VASPLAT);
	advance_and_verify(c, TOKEN_ELLIPSIS);
	advance_and_verify(c, TOKEN_CT_VAARG);
	if (try_consume(c, TOKEN_LBRACKET))
	{
		if (!parse_range(c, &expr->vasplat_expr)) return poisoned_expr;
		if (expr->vasplat_expr.range_type == RANGE_SINGLE_ELEMENT)
		{
			PRINT_ERROR_AT(expr, "...$vaarg expected a range.");
			return poisoned_expr;
		}
		CONSUME_OR_RET(TOKEN_RBRACKET, poisoned_expr);
	}
	RANGE_EXTEND_PREV(expr);
	return expr;
}
/**
 * param_list ::= ('...' arg | arg (',' arg)*)?
 *
 * parameter ::= ((param_path '=')? expr) | param_path
 */
bool parse_arg_list(ParseContext *c, Expr ***result, TokenType param_end, bool vasplat)
{
	*result = NULL;
	while (1)
	{
		Expr *expr = NULL;
		SourceLoc start_span = c->span;

		if (peek(c) == TOKEN_COLON && (token_is_param_name(c->tok) || tok_is(c, TOKEN_CT_EVAL)))
		{
			// Create the parameter expr
			expr = expr_new_loc(EXPR_NAMED_ARGUMENT, &start_span);
			expr->named_argument_expr.name = symstr(c);
			expr->named_argument_expr.name_span = make_loc(c->span);
			advance(c);
			advance(c);
			ASSIGN_EXPR_OR_RET(expr->named_argument_expr.value, parse_expr(c), false);
			RANGE_EXTEND_PREV(expr);
			goto DONE;
		}
		if (vasplat && tok_is(c, TOKEN_ELLIPSIS) && peek(c) == TOKEN_CT_VAARG)
		{
			ASSIGN_EXPR_OR_RET(expr, parse_vasplat(c), false);
			goto DONE;
		}
		ASSIGN_EXPR_OR_RET(expr, parse_expr(c), false);
		if (expr->expr_kind == EXPR_CT_EVAL && try_consume(c, TOKEN_COLON))
		{
			Expr *inner = expr;
			expr = expr_new_loc(EXPR_NAMED_EVAL_ARGUMENT, &start_span);
			expr->eval_named_argument_expr.name = inner;
			ASSIGN_EXPR_OR_RET(expr->eval_named_argument_expr.value, parse_expr(c), false);
		}
DONE:
		vec_add(*result, expr);
		if (!try_consume(c, TOKEN_COMMA))
		{
			return true;
		}
		if (tok_is(c, param_end)) return true;
	}
}

/**
 * param_list ::= ('...' arg | arg (',' arg)*)?
 *
 * parameter ::= ((param_path '=')? expr) | param_path
 */
static bool parse_init_list(ParseContext *c, Expr ***result, TokenType param_end, bool *splat, bool vasplat)
{
	*result = NULL;
	if (splat) *splat = false;
	while (1)
	{
		Expr *expr = NULL;
		DesignatorElement **path;
		SourceLoc start_span = c->span;

		if (!parse_param_path(c, &path)) return false;
		if (path != NULL)
		{
			// Create the parameter expr
			expr = expr_new_loc(EXPR_DESIGNATOR, &start_span);
			expr->designator_expr.path = path;

			if (try_consume(c, TOKEN_EQ))
			{
				ASSIGN_EXPR_OR_RET(expr->designator_expr.value, parse_expr(c), false);
			}
			RANGE_EXTEND_PREV(expr);
			goto DONE;
		}
		if (vasplat && tok_is(c, TOKEN_ELLIPSIS) && peek(c) == TOKEN_CT_VAARG)
		{
			ASSIGN_EXPR_OR_RET(expr, parse_vasplat(c), false);
			goto DONE;
		}
		if (splat)
		{
			if (*splat)
			{
				PRINT_ERROR_HERE("'...' is only allowed on the last argument in a call.");
				return false;
			}
			*splat = try_consume(c, TOKEN_ELLIPSIS);
		}
		ASSIGN_EXPR_OR_RET(expr, parse_expr(c), false);
	DONE:
		vec_add(*result, expr);
		if (!try_consume(c, TOKEN_COMMA))
		{
			return true;
		}
		if (tok_is(c, param_end)) return true;
		if (splat && *splat)
		{
		}
	}
}

/**
 * expression_list ::= decl_or_expr+
 */
Expr *parse_expression_list(ParseContext *c, bool allow_decls)
{
	Expr *expr_list = EXPR_NEW_TOKEN(EXPR_EXPRESSION_LIST);
	while (1)
	{
		ASSIGN_EXPR_OR_RET(Expr *expr, parse_decl_or_expr(c), poisoned_expr);
		if (expr->expr_kind == EXPR_DECL && !allow_decls)
		{
			PRINT_ERROR_HERE("This looks like a declaration, which isn't allowed here.");
			return poisoned_expr;
		}
		vec_add(expr_list->expression_list, expr);
		if (!try_consume(c, TOKEN_COMMA)) break;
	}
	return expr_list;
}

Expr *parse_ct_expression_list(ParseContext *c, bool allow_decl)
{
	Expr *expr_list = EXPR_NEW_TOKEN(EXPR_EXPRESSION_LIST);
	while (1)
	{
		Expr *expr;
		if (tok_is(c, TOKEN_VAR))
		{
			ASSIGN_DECL_OR_RET(Decl *decl, parse_var_decl(c), poisoned_expr);
			if (!allow_decl)
			{
				PRINT_ERROR_HERE("This looks like a declaration, which isn't allowed here.");
				return poisoned_expr;
			}
			expr = expr_new(EXPR_DECL, decl->loc);
			expr->decl_expr = decl;
		}
		else
		{
			ASSIGN_EXPR_OR_RET(expr, parse_decl_or_expr(c), poisoned_expr);
		}
		vec_add(expr_list->expression_list, expr);
		if (!try_consume(c, TOKEN_COMMA)) break;
	}
	return expr_list;
}

/**
 * type_expr ::= void | any | int | short ... etc
 *
 * @param c the context
 * @param left must be null.
 * @param lhs_start unused
 * @return Expr *
 */
static Expr *parse_type_identifier(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	return parse_type_expression_with_path(c, NULL);
}

/**
 * splat_expr ::= '...' expr
 *
 * @param c the context
 * @param left must be null.
 * @param lhs_start unused
 * @return Expr *
 */
static Expr *parse_splat(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_SPLAT);
	advance_and_verify(c, TOKEN_ELLIPSIS);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expr(c), poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

static Expr *parse_type_property_expr(ParseContext *c, Expr *type)
{
	advance_and_verify(c, TOKEN_SCOPE);
	if (try_consume(c, TOKEN_TYPEID))
	{
		TypeInfo *info = type->type_expr;
		if (info->resolve_status == RESOLVE_DONE)
		{
			type->expr_kind = EXPR_CONST;
			type->const_expr.const_kind = CONST_TYPEID;
			type->const_expr.typeid = info->type;
			type->type = type_typeid;
		}
		else
		{
			type->expr_kind = EXPR_TYPEID;
		}
		RANGE_EXTEND_PREV(type);
		return type;
	}
	Expr *expr = expr_new(EXPR_TYPE_PROPERTY, type->loc);
	expr->type_property_expr.type = type;
	expr->type_property_expr.token_span = make_loc(c->span);
	expr->type_property_expr.property = symstr(c);
	if (try_consume(c, TOKEN_IDENT))
	{
		RANGE_EXTEND_PREV(expr);
		return expr;
	}
	PRINT_ERROR_HERE("A type property, like 'name' or 'size' was expected after '::'");
	return poisoned_expr;
}

/**
 * type_expr ::= type (`::` IDENT)?
 */
static Expr *parse_type_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_TYPEINFO);
	ASSIGN_TYPE_OR_RET(TypeInfo *type, parse_optional_type(c), poisoned_expr);
	expr->loc = type->loc;
	expr->type_expr = type;
	expr->type = type_typeinfo;
	if (type->resolve_status == RESOLVE_DONE) expr->resolve_status = RESOLVE_DONE;
	if (tok_is(c, TOKEN_SCOPE))
	{
		return parse_type_property_expr(c, expr);
	}
	return expr;
}

/**
 * ct_stringify ::= $stringify '(' expr ')'
 *
 * @param c the context
 * @param left must be null
 * @param lhs_start unused
 * @return Expr *
 */
static Expr *parse_ct_stringify(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	SourceLoc start_span = c->span;
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	SourceLoc start_loc = c->prev_span;
	uint32_t start_offset = start_loc.offset + start_loc.length;
	ASSIGN_EXPR_OR_RET(Expr *inner, parse_expr(c), poisoned_expr);
	uint32_t end_loc = c->span.offset;
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	if (inner->expr_kind == EXPR_HASH_IDENT || (inner->expr_kind == EXPR_VAARG))
	{
		Expr *expr = expr_new(EXPR_STRINGIFY, make_loc(start_span));
		expr->inner_expr = inner;
		RANGE_EXTEND_PREV(expr);
		return expr;
	}
	File *file = source_file_by_id(start_span.file_id);
	return expr_new_const_string(make_loc(start_span), str_copy(file->contents + start_offset, end_loc - start_offset));
}

/**
 * unary_expr ::= unary_op unary_prec_expr
 */
static Expr *parse_unary_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Did not expect a left hand side!");

	if (tok_is(c, TOKEN_MINUS))
	{
		if (peek(c) == TOKEN_INTEGER)
		{
			advance(c);
			return parse_integer_expr(c, true);
		}
	}
	bool is_bangbang = tok_is(c, TOKEN_BANGBANG);
	Expr *unary = EXPR_NEW_TOKEN(EXPR_UNARY);
	if (c->tok == TOKEN_CT_AND)
	{
		PRINT_ERROR_HERE("'&&&' is the compile time '&&' operator. If you want to take a temp address of an address, use () or space to clarify the intent, e.g. '&&(&a)'.");
		return poisoned_expr;
	}
	unary->unary_expr.operator = unaryop_from_token(c->tok);
	ASSERT(unary->unary_expr.operator != UNARYOP_ERROR);
	advance(c);
	Expr *right_side = parse_precedence(c, PREC_UNARY);

	CHECK_EXPR_OR_RET(right_side);
	unary->unary_expr.expr = right_side;
	RANGE_EXTEND_PREV(unary);
	if (is_bangbang)
	{
		Expr *outer = expr_new_expr(EXPR_UNARY, unary);
		outer->unary_expr = (ExprUnary) { .expr = unary, .operator = UNARYOP_NOT };
		return outer;
	}
	return unary;
}

static Expr *parse_throw_expr(ParseContext *c, Expr *left_side, SourceLoc *lhs_start)
{
	ASSERT(expr_ok(left_side));
	if (left_side->expr_kind == EXPR_TYPEINFO)
	{
		PRINT_ERROR_AT(left_side, "Expected a fault before '~'.");
		return poisoned_expr;
	}
	advance_and_verify(c, TOKEN_BIT_NOT);
	Expr *expr = expr_new_loc(EXPR_OPTIONAL, lhs_start);
	expr->inner_expr = left_side;
	RANGE_EXTEND_PREV(expr);
	return expr;
}


/**
 * post_unary_expr ::= <expr> unary_op
 */
static Expr *parse_post_unary(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	ASSERT(expr_ok(left));
	Expr *unary = expr_new_loc(EXPR_POST_UNARY, lhs_start);
	unary->unary_expr.expr = left;
	unary->unary_expr.operator = unaryop_from_token(c->tok);
	advance(c);
	RANGE_EXTEND_PREV(unary);
	return unary;
}

/**
 * elvis_expr := <left> ?: ternary_prec_expr
 */
static Expr *parse_elvis_expr(ParseContext *c, Expr *left_side, SourceLoc *lhs_start)
{
	ASSERT(expr_ok(left_side));

	Expr *expr_ternary = expr_new_loc(EXPR_TERNARY, lhs_start);
	expr_ternary->ternary_expr.cond = exprid(left_side);
	advance_and_verify(c, TOKEN_ELVIS);
	expr_ternary->ternary_expr.then_expr = 0;
	ASSIGN_EXPRID_OR_RET(expr_ternary->ternary_expr.else_expr, parse_precedence(c, PREC_ORELSE), poisoned_expr);
	RANGE_EXTEND_PREV(expr_ternary);
	return expr_ternary;
}

/**
 * ternary_optional_expr ::= optional_expr | ternary_expr
 * optional_expr ::= <left> '?' '!'?
 * ternary_expr ::= <left> '?' expr ':' ternary_prec_expr
 */
static Expr *parse_ternary_expr(ParseContext *c, Expr *left_side, SourceLoc *lhs_start)
{
	ASSERT(expr_ok(left_side));

	Expr *expr = expr_new_loc(EXPR_TERNARY, lhs_start);
	bool is_const = tok_is(c, TOKEN_CT_TERNARY);
	advance(c);

	if (is_const)
	{
		expr->ternary_expr.is_const = true;
	}

	// Otherwise we have a ternary
	expr->ternary_expr.cond = exprid(left_side);
	// LHS is a plain expression
	ASSIGN_EXPR_OR_RET(Expr *true_expr, parse_expr(c), poisoned_expr);
	expr->ternary_expr.then_expr = exprid(true_expr);
	CONSUME_OR_RET(TOKEN_COLON, poisoned_expr);

	// RHS is ternary prec, to get right -> left associativity
	ASSIGN_EXPRID_OR_RET(expr->ternary_expr.else_expr, parse_precedence(c, PREC_TERNARY), poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * grouping_expr ::= cast_expr | group_expr
 *
 * cast_expr ::= '(' type ')' expr
 * group_expr ::= '(' expr ')'
 *
 * When parsing we retain EXPR_GROUP in order to require explicit parentheses later
 * as needed.
 */
static Expr *parse_grouping_expr(ParseContext *c, Expr *left, SourceLoc *lhs_span UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	SourceLoc span = c->span;
	advance_and_verify(c, TOKEN_LPAREN);
	ASSIGN_EXPR_OR_RET(Expr *expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	// Look at what follows.
	switch (expr->expr_kind)
	{
		case EXPR_TYPEINFO:
		{
			TypeInfo *info = expr->type_expr;
			if (tok_is(c, TOKEN_LBRACE))
			{
				ASSIGN_EXPR_OR_RET(expr, parse_type_compound_literal_expr_after_type(c, info), poisoned_expr);
				*sourcelocptr(expr->loc) = extend_loc_with_token(&span, sourcelocptr(expr->loc));
				return expr;
			}
			// Create a cast expr
			if (rules[c->tok].prefix)
			{
				Precedence prec = tok_is(c, TOKEN_LBRACE) ? PREC_PRIMARY : PREC_CALL;
				ASSIGN_EXPRID_OR_RET(ExprId inner, parse_precedence(c, prec), poisoned_expr);
				*expr = (Expr) {.expr_kind = EXPR_CAST,
						.loc = make_loc(span),
						.cast_expr.type_info = type_infoid(info),
						.cast_expr.expr = inner};
				RANGE_EXTEND_PREV(expr);
			}
			break;
		}
		case EXPR_BINARY:
			expr->binary_expr.grouped = true;
			break;
		case EXPR_TERNARY:
			expr->ternary_expr.grouped = true;
			break;
		default:
			break;
	}
	return expr;
}


static bool index_expr_match(Expr *expr1, Expr *expr2)
{
	if (expr1->expr_kind != EXPR_CONST || expr1->const_expr.const_kind != CONST_INTEGER) return false;
	if (expr2->expr_kind != EXPR_CONST || expr2->const_expr.const_kind != CONST_INTEGER) return false;
	return int_comp(expr1->const_expr.ixx, expr2->const_expr.ixx, BINARYOP_EQ);
}

static bool designators_match(DesignatorElement **el1, DesignatorElement **el2)
{
	int len = vec_size(el1);
	if (len != vec_size(el2)) return false;
	for (int i = 0; i < len; i++)
	{
		DesignatorElement *el = el1[i];
		DesignatorElement *other = el2[i];
		if (el->kind != other->kind) return false;
		switch (el->kind)
		{
			case DESIGNATOR_FIELD:
				if (el->field_expr->expr_kind != EXPR_UNRESOLVED_IDENTIFIER) return false;
				if (other->field_expr->expr_kind != EXPR_UNRESOLVED_IDENTIFIER) return false;
				if (el->field_expr->unresolved_ident_expr.ident != other->field_expr->unresolved_ident_expr.ident) return false;
				continue;
			case DESIGNATOR_RANGE:
				if (!index_expr_match(el->index_end_expr, other->index_end_expr)) return false;
				FALLTHROUGH;
			case DESIGNATOR_ARRAY:
				if (!index_expr_match(el->index_expr, other->index_expr)) return false;
				continue;
			default:
				UNREACHABLE
		}
	}
	return true;
}

/**
 * initializer_list
 * 	: '{' initializer_values '}'
 *	| '{' initializer_values ',' '}'
 *	;
 *
 * initializer_values
 *	: initializer
 *	| initializer_values ',' initializer
 *	;
 *
 */
static Expr *parse_initializer_list(ParseContext *c, Expr *left, SourceLoc *lhs_span UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *initializer_list = EXPR_NEW_TOKEN(EXPR_INITIALIZER_LIST);
	advance_and_verify(c, TOKEN_LBRACE);
	Expr *splat = NULL;
	bool duplicates = false;
	if (!try_consume(c, TOKEN_RBRACE))
	{
		Expr **exprs = NULL;
		if (!parse_init_list(c, &exprs, TOKEN_RBRACE, NULL, true)) return poisoned_expr;
		int designated = -1;
		int elements = vec_size(exprs);
		for (int i = 0; i < elements; i++)
		{
			Expr *expr = exprs[i];
			if (i == 0 && expr->expr_kind == EXPR_SPLAT)
			{
				splat = expr;
				continue;
			}
			if (expr->expr_kind == EXPR_DESIGNATOR)
			{
				if (designated == 0)
				{
					designated = expr->designator_expr.path[0]->kind == DESIGNATOR_FIELD ? 1 : 2;
					goto ERROR;
				}
				designated = expr->designator_expr.path[0]->kind == DESIGNATOR_FIELD ? 1 : 2;
				if (duplicates) continue;
				for (int j = 0; j < i; j++)
				{
					Expr *other = exprs[j];
					if (other->expr_kind != EXPR_DESIGNATOR) continue;
					if (designators_match(expr->designator_expr.path, other->designator_expr.path))
					{
						PRINT_ERROR_AT(expr, "This element is assigned twice in the same initializer.");
						SEMA_NOTE(exprs[j], "The previous assignment was here.");
						duplicates = true;
						break;
					}
				}
				continue;
			}
			if (designated > 0) goto ERROR;
			designated = 0;
			continue;
ERROR:;
			const char *error = designated == 1 ? ".field" : "[1]";
			RETURN_PRINT_ERROR_AT(poisoned_expr, expr, "You’re using both named and unnamed values "
				"in the same initializer. Try using either all '%s = value' or all regular values — "
				"but not both together.", error);
		}
		if (!try_consume(c, TOKEN_RBRACE))
		{
			PRINT_ERROR_HERE("A comma or '}' was expected here.");
			return poisoned_expr;
		}
		RANGE_EXTEND_PREV(initializer_list);
		if (designated > 0)
		{
			if (splat)
			{
				vec_erase_front(exprs, 1);
				splat = splat->inner_expr;
			}
			initializer_list->designated_init = (ExprDesignatedInit) { .splat = splat, .list = exprs };
			initializer_list->expr_kind = EXPR_DESIGNATED_INITIALIZER_LIST;
		}
		else
		{
			initializer_list->initializer_list = exprs;
		}
	}
	RANGE_EXTEND_PREV(initializer_list);
	return duplicates ? poisoned_expr : initializer_list;
}

static Expr *parse_orelse(ParseContext *c, Expr *left_side, SourceLoc *lhs_start)
{
	ASSERT(left_side && expr_ok(left_side));

	advance_and_verify(c, TOKEN_QUESTQUEST);

	Expr *right_side;
	// Assignment operators have precedence right -> left.
	ASSIGN_EXPR_OR_RET(right_side, parse_precedence(c, PREC_ORELSE), poisoned_expr);

	Expr *expr = expr_new_binary(make_loc(*lhs_start), left_side, right_side, BINARYOP_ELSE);

	RANGE_EXTEND_PREV(expr);
	return expr;
}

static Expr *parse_binary(ParseContext *c, Expr *left_side, SourceLoc *start)
{
	ASSERT(left_side && expr_ok(left_side));

	// Remember the operator.
	TokenType operator_type = c->tok;

	advance(c);

	Expr *right_side;
	// Assignment operators have precedence right -> left.
	if (rules[operator_type].prec == PREC_ASSIGNMENT)
	{
		ASSIGN_EXPR_OR_RET(right_side, parse_precedence(c, PREC_ASSIGNMENT), poisoned_expr);
	}
	else
	{
		ASSIGN_EXPR_OR_RET(right_side, parse_precedence(c, rules[operator_type].prec + 1), poisoned_expr);
	}

	Expr *expr = expr_new_binary(make_loc(*start), left_side, right_side, binaryop_from_token(operator_type));

	RANGE_EXTEND_PREV(expr);
	return expr;
}

static Expr *parse_call_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	ASSERT(left && expr_ok(left));

	Expr **params = NULL;
	advance_and_verify(c, TOKEN_LPAREN);
	Decl **body_args = NULL;
	if (!tok_is(c, TOKEN_RPAREN) && !tok_is(c, TOKEN_EOS))
	{
		// Pick a modest guess.
		params = VECNEW(Expr*, 8);
		if (!parse_arg_list(c, &params, TOKEN_RPAREN, true)) return poisoned_expr;
	}
	if (try_consume(c, TOKEN_EOS))
	{
		if (!parse_next_may_be_type_or_ident(c))
		{
			if (token_is_keyword_ident(c->tok) && c->span.row == c->prev_span.row)
			{
				PRINT_ERROR_HERE("'%s' is a keyword, and can't be used as a parameter name.", symstr(c));
				return poisoned_expr;
			}
			PRINT_ERROR_LAST("Expected an ending ')'. Did you forget a ')' before this ';'?");
			return poisoned_expr;
		}
		if (!parse_parameters(c, &body_args, NULL, NULL, PARAM_PARSE_CALL)) return poisoned_expr;
	}
	if (!tok_is(c, TOKEN_RPAREN))
	{
		PRINT_ERROR_LAST("Expected the ending ')' here.");
		return poisoned_expr;
	}
	advance(c);

	Expr *call = expr_new_loc(EXPR_CALL, lhs_start);
	call->call_expr.function = exprid(left);
	call->call_expr.arguments = params;
	RANGE_EXTEND_PREV(call);
	if (body_args && !tok_is(c, TOKEN_LBRACE))
	{
		PRINT_ERROR_HERE("Expected a macro body here.");
		return poisoned_expr;
	}
	int force_inline = -1;
	while (tok_is(c, TOKEN_AT_IDENT))
	{
		AttributeType attr_type = attribute_by_name(symstr(c));
		advance(c);
		int new_inline = attr_type == ATTRIBUTE_INLINE;
		switch (attr_type)
		{
			case ATTRIBUTE_PURE:
				if (call->call_expr.attr_pure)
				{
					PRINT_ERROR_LAST("Repeat of the same attribute is not allowed.");
					return poisoned_expr;
				}
				call->call_expr.attr_pure = true;
				continue;
			case ATTRIBUTE_INLINE:
			case ATTRIBUTE_NOINLINE:
				if (force_inline == new_inline)
				{
					PRINT_ERROR_LAST("Repeat of the same attribute is not allowed.");
					return poisoned_expr;
				}
				if (force_inline != -1)
				{
					PRINT_ERROR_LAST("@inline and @noinline cannot be combined");
					return poisoned_expr;
				}
				force_inline = new_inline;
				continue;
			default:
				PRINT_ERROR_LAST("Only '@pure', '@inline' and '@noinline' are valid attributes for calls.");
				return poisoned_expr;
		}
	}
	if (tok_is(c, TOKEN_AT_TYPE_IDENT))
	{
		PRINT_ERROR_HERE("User defined attributes are not allowed, only @pure, @inline and @noinline.");
		return poisoned_expr;
	}
	if (force_inline != -1)
	{
		call->call_expr.attr_force_inline = force_inline == 1;
		call->call_expr.attr_force_noinline = force_inline == 0;
	}
	Ast *body = NULL;
	if (tok_is(c, TOKEN_LBRACE))
	{
		ASSIGN_AST_OR_RET(body, parse_compound_stmt(c), poisoned_expr);
	}

	if (body || body_args)
	{
		Expr *macro_body = expr_new(EXPR_MACRO_BODY, call->loc);
		macro_body->macro_body_expr.body = body;
		macro_body->macro_body_expr.body_arguments = body_args;
		call->call_expr.macro_body = exprid(macro_body);
	}

	return call;
}

/**
 * subscript ::= '[' range_expr ']'
 */
static Expr *parse_subscript_expr(ParseContext *c, Expr *left, SourceLoc *lhs_span)
{
	ASSERT(left && expr_ok(left));
	advance_and_verify(c, TOKEN_LBRACKET);

	Expr *subs_expr = expr_new_loc(EXPR_SUBSCRIPT, lhs_span);
	subs_expr->subscript_expr.expr = exprid(left);

	Range range = { .range_type = RANGE_DYNAMIC };
	if (!parse_range(c, &range)) return poisoned_expr;
	CONSUME_OR_RET(TOKEN_RBRACKET, poisoned_expr);
	if (range.range_type == RANGE_SINGLE_ELEMENT)
	{
		subs_expr->subscript_expr.index = (SubscriptIndex) {
				.expr = range.start,
				.start_from_end = range.start_from_end
		};
	}
	else
	{
		subs_expr->expr_kind = EXPR_SLICE;
		subs_expr->slice_expr.expr = exprid(left);
		subs_expr->slice_expr.range = range;
	}
	RANGE_EXTEND_PREV(subs_expr);
	return subs_expr;
}

/**
 * generic_expr ::= IDENT generic_parameters
 */
static Expr *parse_generic_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	ASSERT(left && expr_ok(left));
	Expr *subs_expr = expr_new_loc(EXPR_GENERIC_IDENT, lhs_start);
	subs_expr->generic_ident_expr.parent = exprid(left);
	if (!parse_generic_expr_list(c, &subs_expr->generic_ident_expr.parameters)) return poisoned_expr;
	RANGE_EXTEND_PREV(subs_expr);
	return subs_expr;
}

/**
 * access_expr ::= '.' primary_expr
 * deref_subscript ::= '.' '[' expr ']'
 */
static Expr *parse_access_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	ASSERT(left && expr_ok(left));
	advance_and_verify(c, TOKEN_DOT);
	if (tok_is(c, TOKEN_LBRACKET))
	{
		Expr *deref = expr_new(EXPR_MAYBE_DEREF, left->loc);
		deref->inner_expr = left;
		return parse_subscript_expr(c, deref, lhs_start);
	}
	Expr *access_expr = expr_new_loc(EXPR_ACCESS_UNRESOLVED, lhs_start);
	access_expr->access_unresolved_expr.parent = left;
	ASSIGN_EXPR_OR_RET(access_expr->access_unresolved_expr.child, parse_precedence(c, PREC_PRIMARY), poisoned_expr);
	RANGE_EXTEND_PREV(access_expr);
	return access_expr;
}

static Expr *parse_ct_ident(ParseContext *c, Expr *left, SourceLoc *lhs_span UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	if (try_consume(c, TOKEN_CT_CONST_IDENT))
	{
		PRINT_ERROR_LAST("Compile time identifiers may not be constants.");
		return poisoned_expr;
	}
	Expr *expr = EXPR_NEW_TOKEN(EXPR_CT_IDENT);
	expr->ct_ident_expr.identifier = symstr(c);
	advance_and_verify(c, TOKEN_CT_IDENT);
	return expr;
}


static Expr *parse_hash_ident(ParseContext *c, Expr *left, SourceLoc *lhs_span UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_HASH_IDENT);
	expr->ct_ident_expr.identifier = symstr(c);
	advance_and_verify(c, TOKEN_HASH_IDENT);
	return expr;
}


/**
 * ct_eval ::= CT_EVAL '(' expr ')'
 */
static Expr *parse_ct_eval(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_CT_EVAL);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}


static Expr *parse_ct_defined(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *defined = expr_new_loc(EXPR_CT_DEFINED, &c->span);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	while (!try_consume(c, TOKEN_RPAREN))
	{

		ASSIGN_EXPR_OR_RET(Expr *expr, parse_decl_or_expr(c), poisoned_expr);
		vec_add(defined->expression_list, expr);
		if (!try_consume(c, TOKEN_COMMA))
		{
			CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
			break;
		}
	}
	RANGE_EXTEND_PREV(defined);
	return defined;

}

/**
 * ct_refect ::= CT_REFLECT '(' expr ')'
 *
 * Note that this is transformed to $Typeof(expr).sizeof.
 */
static Expr *parse_ct_reflect(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = expr_new_loc(EXPR_CT_REFLECT, &c->span);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);

	RANGE_EXTEND_PREV(expr);
	return expr;
}


/**
 * ct_checks ::= CT_EMBED '(' constant_expr (',' constant_expr)? ')'
 */
static Expr *parse_ct_embed(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *embed = EXPR_NEW_TOKEN(EXPR_EMBED);
	advance_and_verify(c, TOKEN_CT_EMBED);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(embed->embed_expr.filename, parse_constant_expr(c), poisoned_expr);
	if (try_consume(c, TOKEN_COMMA))
	{
		ASSIGN_EXPR_OR_RET(embed->embed_expr.len, parse_constant_expr(c), poisoned_expr);
	}
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	RANGE_EXTEND_PREV(embed);
	return embed;
}

/**
 * lengthof ::= LENGTHOF '(' expr ')'
 * flat_path ::= expr ('.' primary) | '[' expr ']')*
 */
static Expr *parse_lengthof(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_LENGTHOF);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

static Expr *parse_ct_feature(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = expr_new_loc(EXPR_CT_FEATURE, &c->span);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	if (compiler.build.warnings.deprecation == WARNING_ERROR) RETURN_PRINT_ERROR_AT(poisoned_expr, expr, "Top declaration '@if' is deprecated except for generic declarations, please use '@feat' instead.");
	PRINT_DEPRECATED_AT(expr->loc, "'$feature' is deprecated, please use '$feat' instead.");
	return expr;
}

static Expr *parse_ct_feat(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = expr_new_loc(EXPR_CT_FEATURE, &c->span);
	advance(c);
	CONSUME_OR_RET(TOKEN_LPAREN, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->inner_expr, parse_expression_list(c, false), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RPAREN, poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * ct_arg ::= VAARG ('.' len) | ('[' '^'? expr ']')
 */
static Expr *parse_vaarg(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_VAARG);
	advance(c);
	if (try_consume(c, TOKEN_DOT))
	{
		if (!tok_is(c, TOKEN_IDENT) || symstr(c) != kw_len)
		{
			PRINT_ERROR_HERE("Expected '.len' after '$vaarg'");
			return poisoned_expr;
		}
		advance(c);
		expr->expr_kind = EXPR_VACOUNT;
		RANGE_EXTEND_PREV(expr);
		return expr;
	}
	CONSUME_OR_RET(TOKEN_LBRACKET, poisoned_expr);
	expr->vaarg_index.start_from_end = try_consume(c, TOKEN_BIT_XOR);
	ASSIGN_EXPRID_OR_RET(expr->vaarg_index.expr, parse_expr(c), poisoned_expr);
	CONSUME_OR_RET(TOKEN_RBRACKET, poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * identifier ::= CONST_IDENT | IDENT
 * Note: if the identifier is "return" (only possible in doc lexing "mode"), create an EXPR_RETVAL instead.
 */
static Expr *parse_identifier(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Unexpected left hand side");
	if (symstr(c) == kw_return)
	{
		Expr *expr = EXPR_NEW_TOKEN(EXPR_RETVAL);
		advance(c);
		return expr;
	}
	Expr *expr = EXPR_NEW_TOKEN(EXPR_UNRESOLVED_IDENTIFIER);
	expr->unresolved_ident_expr.ident = symstr(c);
	expr->unresolved_ident_expr.is_const = tok_is(c, TOKEN_CONST_IDENT);
	advance(c);
	return expr;
}


static Expr *parse_ident_start_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	ASSERT(!left && "Unexpected left hand side");
	Path *path;
	if (!parse_path_prefix(c, &path)) return poisoned_expr;
	switch (c->tok)
	{
		case TOKEN_IDENT:
		case TOKEN_CONST_IDENT:
		case TOKEN_AT_IDENT:
		{
			Expr *expr = parse_identifier(c, NULL, lhs_start);
			expr->unresolved_ident_expr.path = path;
			if (path)
			{
				*sourcelocptr(expr->loc) = extend_loc_with_token(sourcelocptr(path->loc), sourcelocptr(expr->loc));
			}
			return expr;
		}
		case TOKEN_TYPE_IDENT:
			return parse_type_expression_with_path(c, path);
		default:
			PRINT_ERROR_HERE("Expected a type, function or constant.");
			return poisoned_expr;
	}
}


/**
 * force_unwrap ::= expr '!!'
 */
static Expr *parse_force_unwrap(ParseContext *c, Expr *left, SourceLoc *lhs_start)
{
	Expr *force_unwrap_expr = expr_new_loc(EXPR_FORCE_UNWRAP, lhs_start);
	advance(c);
	force_unwrap_expr->inner_expr = left;
	RANGE_EXTEND_PREV(force_unwrap_expr);
	return force_unwrap_expr;
}


/**
 * builtin ::= '$$' IDENT
 * compiler_const ::= '$$' CONST_IDENT
 *
 * Note this code accepts any ident as builtin, and relies on the lexer to prevent space between tokens.
 */
static Expr *parse_builtin(ParseContext *c, Expr *left, SourceLoc *loc UNUSED)
{
	ASSERT(!left && "Had left hand side");
	Expr *expr = EXPR_NEW_TOKEN(EXPR_BUILTIN);
	if (!token_is_some_ident(peek(c)))
	{
		PRINT_ERROR_HERE("Unexpected '$$', did you mean to write a builtin?");
		return poisoned_expr;
	}
	advance_and_verify(c, TOKEN_BUILTIN);
	expr->builtin_expr.ident = symstr(c);
	*sourcelocptr(expr->loc) = extend_loc_with_token(sourcelocptr(expr->loc), &c->span);
	if (try_consume(c, TOKEN_CONST_IDENT))
	{
		expr->expr_kind = EXPR_COMPILER_CONST;
		return expr;
	}
	advance(c);
	return expr;
}


static int read_int_suffix(const char *string, size_t loc, size_t len, char c)
{
	switch (c | 32)
	{
		case 'l':
			if (loc == len - 2 && (string[loc + 1] | 32) == 'l') return 128;
			if (loc != len - 1) return -1;
			return 64;
		case 'u':
			if (loc == len - 3 && (string[loc + 1] | 32) == 'l' && (string[loc + 2] | 32) == 'l') return 128;
			if (loc == len - 2 && (string[loc + 1] | 32) == 'l') return 64;
			return 0;
		default:
			return -1;
	}
}

static Expr *parse_integer_expr(ParseContext *c, bool negated)
{
	Expr *expr_int = EXPR_NEW_TOKEN(EXPR_CONST);
	if (negated) *sourcelocptr(expr_int->loc) = extend_loc_with_token(&c->prev_span, &c->span);
	expr_int->resolve_status = RESOLVE_DONE;
	size_t len = c->data.lex_len;
	const char *string = symstr(c);
	Int128 ixx = { .low = 0 };
	int type_bits = 0;
	int hex_characters = 0;
	int is_decimal = false;
	bool wrapped = false;
	bool set_unsigned = false;
	uint64_t max;
	unsigned radix = 10;
	switch (len > 2 ? (string[1] | 32) : '0')
	{
		case 'x':
			radix = 16;
			max = UINT64_MAX >> 4;
			for (size_t loc = 2; loc < len; loc++)
			{
				char ch = string[loc];
				switch (ch | 32)
				{
					case 'u':
						type_bits = read_int_suffix(string, loc, len, ch);
						set_unsigned = true;
						goto EXIT;
					case 'l':
						type_bits = read_int_suffix(string, loc, len, ch);
						goto EXIT;
					case '_' | 32:
						continue;
					default:
						break;
				}
				if (ixx.high > max) wrapped = true;
				ixx = i128_shl64(ixx, 4);
				ixx = i128_add64(ixx, (uint64_t) char_hex_to_nibble(ch));
				hex_characters++;
			}
			break;
		case 'o':
			radix = 8;
			max = UINT64_MAX >> 3;
			for (size_t loc = 2; loc < len; loc++)
			{
				char ch = string[loc];
				switch (ch | 32)
				{
					case 'u':
						type_bits = read_int_suffix(string, loc, len, ch);
						set_unsigned = true;
						goto EXIT;
					case 'l':
						type_bits = read_int_suffix(string, loc, len, ch);
						goto EXIT;
					case '_' | 32:
						continue;
					default:
						break;
				}
				if (ixx.high > max) wrapped = true;
				ixx = i128_shl64(ixx, 3);
				ixx = i128_add64(ixx, (uint64_t)(ch - '0'));
			}
			break;
		case 'b':
			radix = 2;
			max = UINT64_MAX >> 1;
			for (size_t loc = 2; loc < len; loc++)
			{
				char ch = string[loc];
				switch (ch | 32)
				{
					case 'u':
						type_bits = read_int_suffix(string, loc, len, ch);
						set_unsigned = true;
						goto EXIT;
					case 'l':
						type_bits = read_int_suffix(string, loc, len, ch);
						goto EXIT;
					case '_' | 32:
						continue;
					default:
						break;
				}
				if (ixx.high > max) wrapped = true;
				ixx = i128_shl64(ixx, 1);
				ixx = i128_add64(ixx, (uint64_t)(ch - '0'));
			}
			break;
		default:
			is_decimal = true;
			for (size_t loc = 0; loc < len; loc++)
			{
				char ch = string[loc];
				switch (ch | 32)
				{
					case 'u':
						type_bits = read_int_suffix(string, loc, len, ch);
						set_unsigned = true;
						goto EXIT;
					case 'l':
						type_bits = read_int_suffix(string, loc, len, ch);
						goto EXIT;
					case '_' | 32:
						continue;
					default:
						break;
				}
				uint64_t old_top = ixx.high;
				ixx = i128_mult64(ixx, 10);
				ixx = i128_add64(ixx, (uint64_t)(ch - '0'));
				if (!wrapped && old_top > ixx.high) wrapped = true;
			}
			break;
	}
EXIT:
	if (wrapped)
	{
		PRINT_ERROR_AT(expr_int, "Integer size exceeded 128 bits, max 128 bits are supported.");
		return poisoned_expr;
	}
	if (negated)
	{
		if (set_unsigned)
		{
			PRINT_ERROR_AT(expr_int, "Negating an explicitly unsigned value is not allowed, but you can place the value inside of (), "
								"like -(%s).", i128_to_string(ixx, radix, false, true));
			return poisoned_expr;
		}
		if (i128_comp(ixx, INT128_MIN, type_u128) == CMP_GT)
		{
			PRINT_ERROR_AT(expr_int, "The negated integer size would exceed an int128.");
			return poisoned_expr;
		}
		ixx = i128_neg(ixx);
	}

	expr_int->const_expr.const_kind = CONST_INTEGER;
	expr_int->const_expr.is_character = false;
	expr_int->const_expr.is_hex = hex_characters > 0;
	Type *types[8] = { type_short, type_ushort, type_int, type_uint, type_long, type_ulong, type_i128, type_u128 };
	BitSize min_bits = compiler.platform.width_c_int;
	bool allow_unsigned = !negated && (!is_decimal || set_unsigned);
	int start;
	switch (type_bits)
	{
		case 64: start = 4; break;
		case 128: start = 6; break;
		default: start = min_bits == 16 ? 0 : 2; break;
	}
	Int result = { .i = ixx, .type = negated ? TYPE_I128 : TYPE_U128};
	Type *type_base = NULL;
	for (int i = start; i < 8; i++)
	{
		bool is_signed = i % 2 == 0;
		if (is_signed && set_unsigned) continue;
		if (!is_signed && !allow_unsigned) continue;
		Type *type = types[i];
		if (int_fits(result, type->type_kind))
		{
			type_base = type;
			result.type = type->type_kind;
			break;
		}
	}
	if (!type_base)
	{
		if (type_bits)
		{
			PRINT_ERROR_AT(expr_int, "'%s' does not fit in a '%c%d' literal.",
						   i128_to_string(ixx, radix, true, false), set_unsigned ? 'u' : 'i', type_bits);
		}
		else
		{
			if (set_unsigned)
			{
				PRINT_ERROR_AT(expr_int, "'%s' does not fit in an unsigned integer literal.",
							   i128_to_string(ixx, radix, false, false));
			}
			else
			{
				if (negated)
				{
					PRINT_ERROR_AT(expr_int, "'%s' does not fit in a signed integer literal.", i128_to_string(ixx, radix, true, false));
				}
				else
				{
					PRINT_ERROR_AT(expr_int, "'%s' does not fit in a signed integer literal, but you can try making it unsigned by appending the 'U' suffix.", i128_to_string(ixx, radix, false, false));
				}
			}
		}
		return poisoned_expr;
	}
	expr_int->const_expr.ixx = result;
	expr_int->type = type_base;
	advance(c);
	return expr_int;
}

Expr *parse_integer(ParseContext *c, Expr *left UNUSED, SourceLoc *lhs_start UNUSED)
{
	return parse_integer_expr(c, false);
}
/**
 * Parse hex, skipping over invalid characters.
 * @param result_pointer ref to place to put the data
 * @param data start pointer
 * @param end end pointer
 */
static void parse_hex(char *result_pointer, const char *data, const char *end)
{
	char *data_current = result_pointer;
	ASSERT(data_current);
	while (data < end)
	{
		int val, val2;
		while ((val = char_hex_to_nibble(*(data++))) < 0) if (data == end) return;
		while ((val2 = char_hex_to_nibble(*(data++))) < 0) {}
		*(data_current++) = (char)((val << 4) | val2);
	}
}

/**
 * Slow base64 -> sextet
 */
static int base64_to_sextet(char c)
{
	if (c >= 'A' && c <= 'Z') return c - 'A';
	if (c >= 'a' && c <= 'z') return c - 'a' + 26;
	if (c >= '0' && c <= '9') return c - '0' + 52;
	if (c == '+') return 62;
	if (c == '/') return 63;
	if (c == '=') return 0;
	return -1;
}
/**
 * Parse hex, skipping over invalid characters.
 * @param result_pointer ref to place to put the data
 * @param result_pointer_end the end of the result data
 * @param data start pointer
 * @param end end pointer
 */
static void parse_base64(char *result_pointer, const char *result_pointer_end, const char *data, const char *end)
{
	char *data_current = result_pointer;
	ASSERT(data_current);
	while (data < end)
	{
		int val, val2, val3, val4;
		while ((val = base64_to_sextet(*(data++))) < 0) if (data == end) goto DONE;
		while ((val2 = base64_to_sextet(*(data++))) < 0) {}
		while ((val3 = base64_to_sextet(*(data++))) < 0) {}
		while ((val4 = base64_to_sextet(*(data++))) < 0) {}
		uint32_t triplet = (uint32_t)((val << 3 * 6) + (val2 << 2 * 6) + (val3 << 6) + val4);
		if (data_current < result_pointer_end) *(data_current++) = (char)((triplet >> 16) & 0xFF);
		if (data_current < result_pointer_end) *(data_current++) = (char)((triplet >> 8) & 0xFF);
		if (data_current < result_pointer_end) *(data_current++) = (char)(triplet & 0xFF);
	}
	DONE:;
}

static Expr *parse_bytes_expr(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	ArrayIndex len = 0;
	char *data = NULL;
	SourceLoc loc = c->span;
	while (c->tok == TOKEN_BYTES)
	{
		ArrayIndex next_len = (ArrayIndex)c->data.bytes_len;
		if (!next_len)
		{
			advance(c);
			continue;
		}
		ArrayIndex new_len = len + next_len;
		char *new_data = MALLOC(new_len + 1);
		if (data)
		{
			memmove(new_data, data, len);
		}
		data = new_data;
		if (c->data.is_base64)
		{
			const char *base64data = c->data.lex_start + 4;
			const char *end = base64data + c->data.lex_len - 1 - 4;
			parse_base64(new_data + len, new_data + len + next_len, base64data, end);
		}
		else
		{
			const char *hexdata =  c->data.lex_start + 2;
			const char *end = hexdata + c->data.lex_len - 1 - 2;
			parse_hex(new_data + len, hexdata, end);
		}
		len = new_len;
		data[len] = 0;
		advance(c);
	}
	if (len == 0)
	{
		PRINT_ERROR_LAST("A byte array must be at least 1 byte long. While an array cannot be zero length, you can initialize a zero length slice using '{}'.");
		return poisoned_expr;
	}
	loc = extend_loc_with_token(&loc, &c->prev_span);
	Expr *expr_bytes = expr_new_loc(EXPR_CONST, &loc);
	expr_bytes->const_expr.bytes.ptr = data;
	expr_bytes->const_expr.bytes.len = len;
	expr_bytes->const_expr.const_kind = CONST_BYTES;
	Type *type = type_get_array(type_char, len);
	expr_bytes->type = type;
	expr_bytes->resolve_status = RESOLVE_DONE;
	return expr_bytes;
}

/**
 * Char literals may be 1, 2, 4, 8 or 16 bytes. They are always unsigned.
 */
static Expr *parse_char_lit(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	Expr *expr_int = EXPR_NEW_TOKEN(EXPR_CONST);
	expr_int->const_expr.is_character = true;
	expr_int->resolve_status = RESOLVE_DONE;
	expr_int->const_expr.ixx.i = c->data.char_value;
	expr_int->const_expr.const_kind = CONST_INTEGER;
	switch (c->data.width)
	{
		case 1:
			expr_int->type = type_char;
			expr_int->const_expr.ixx.type = TYPE_U8;
			break;
		case 2:
			expr_int->type = type_ushort;
			expr_int->const_expr.ixx.type = TYPE_U16;
			break;
		case 3:
		case 4:
			expr_int->type = type_uint;
			expr_int->const_expr.ixx.type = TYPE_U32;
			break;
		case 5:
		case 6:
		case 7:
		case 8:
			expr_int->type = type_ulong;
			expr_int->const_expr.ixx.type = TYPE_U64;
			break;
		default:
			expr_int->type = type_u128;
			expr_int->const_expr.ixx.type = TYPE_U128;
			break;
	}
	advance(c);
	return expr_int;
}

/**
 * Parse a double from the underlying string into a constant.
 */
static Expr *parse_double(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	char *err;
	Expr *number = EXPR_NEW_TOKEN(EXPR_CONST);
	const char *original = symstr(c);
	bool is_hex = original[0] == '0' && (original[1] == 'x' || original[1] == 'X');
	// This is set to try to print in a similar manner as the input.
	number->const_expr.is_hex = is_hex;
	Float f = is_hex ? float_from_hex(original, &err) : float_from_string(original, &err);
	if (f.type == TYPE_POISONED)
	{
		PRINT_ERROR_HERE(err);
		return poisoned_expr;
	}
	number->const_expr.fxx = f;
	switch (number->const_expr.fxx.type)
	{
		case TYPE_F64:
			number->type = type_double;
			break;
		case TYPE_F32:
			number->type = type_float;
			break;
		case TYPE_F16:
			number->type = type_float16;
			break;
		case TYPE_BF16:
			number->type = type_bfloat;
			break;
		default:
			UNREACHABLE
	}
	number->const_expr.const_kind = CONST_FLOAT;
	number->resolve_status = RESOLVE_DONE;
	advance(c);
	return number;
}


bool parse_joined_strings(ParseContext *c, const char **str_ref, size_t *len_ref)
{
	if (str_ref) *str_ref = NULL;
	const char *str = symstr(c);
	size_t len = c->data.strlen;
	advance_and_verify(c, TOKEN_STRING);
	// Simple string optimization.
	if (str_ref && c->tok != TOKEN_STRING && !(tok_is(c, TOKEN_DOCS_EOL) && peek(c) == TOKEN_STRING))
	{
		*str_ref = str;
		if (len_ref) *len_ref = len;
		return true;
	}
	// Now handle multiple strings
	if (str_ref)
	{
		scratch_buffer_clear();
	}
	scratch_buffer_append_len(str, len);

	// Skip EOL for contracts
	if (tok_is(c, TOKEN_DOCS_EOL) && peek(c) == TOKEN_STRING) advance(c);
	while (tok_is(c, TOKEN_STRING))
	{
		// Grab the token.
		size_t next_len = c->data.strlen;
		len += next_len;
		if (!next_len)
		{
			// Zero length so just continue.
			advance_and_verify(c, TOKEN_STRING);
			continue;
		}
		str = symstr(c);
		// We might overrun the buffer with this, so then we need to do a copy.
		if (!scratch_buffer_may_append(next_len))
		{
			// If it is not imperative we keep it, we skip here.
			if (!str_ref) goto ADVANCE;
			if (!*str_ref)
			{
				*str_ref = scratch_buffer_copy();
			}
			else
			{
				*str_ref = str_cat_len(*str_ref, len - scratch_buffer_len() - next_len, scratch_buffer_ptr(), scratch_buffer_len());
			}
			scratch_buffer_clear();
			// It might still overrun if it's too big:
			if (!scratch_buffer_may_append(next_len))
			{
				*str_ref = str_cat_len(*str_ref, len - next_len, str, next_len);
				goto ADVANCE;
			}
		}
		scratch_buffer_append_len(str, next_len);
ADVANCE:;
		advance_and_verify(c, TOKEN_STRING);
		if (tok_is(c, TOKEN_DOCS_EOL) && peek(c) == TOKEN_STRING) advance(c);
	}
	if (len > UINT32_MAX)
	{
		PRINT_ERROR_HERE("String exceeded max size.");
		return false;
	}
	// If we don't keep it, we're done.
	if (!str_ref) return true;

	if (*str_ref)
	{
		*str_ref = str_cat_len(*str_ref, len - scratch_buffer_len(), scratch_buffer_ptr(), scratch_buffer_len());
	}
	else
	{
		*str_ref = scratch_buffer_copy();
	}
	if (len_ref) *len_ref = len;
	return true;
}
/**
 * string_literal ::= STRING+
 */
static Expr *parse_string_literal(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	Expr *expr_string = EXPR_NEW_TOKEN(EXPR_CONST);
	const char *str;
	size_t len;
	if (!parse_joined_strings(c, &str, &len)) return poisoned_expr;
	expr_string->const_expr.bytes.ptr = str;
	expr_string->const_expr.bytes.len = (uint32_t)len;
	expr_string->type = type_string;
	expr_string->const_expr.const_kind = CONST_STRING;
	expr_string->resolve_status = RESOLVE_DONE;
	return expr_string;
}

/*
 * bool ::= 'true' | 'false'
 */
static Expr *parse_bool(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	Expr *number = EXPR_NEW_TOKEN(EXPR_CONST);
	number->const_expr = (ExprConst) { .b = tok_is(c, TOKEN_TRUE), .const_kind = CONST_BOOL };
	number->type = type_bool;
	number->resolve_status = RESOLVE_DONE;
	advance(c);
	return number;
}

/**
 * Parse 'null', creating a const void* with zero address.
 */
static Expr *parse_null(ParseContext *c, Expr *left, SourceLoc *lhs_start UNUSED)
{
	ASSERT(!left && "Had left hand side");
	Expr *number = EXPR_NEW_TOKEN(EXPR_CONST);
	number->const_expr.const_kind = CONST_POINTER;
	number->const_expr.ptr = 0;
	number->type = type_voidptr;
	number->resolve_status = RESOLVE_DONE;
	advance(c);
	return number;
}

/**
 * Expects an initializer list, then appends the type making it a compound expr rather than initializer list.
 */
Expr *parse_type_compound_literal_expr_after_type(ParseContext *c, TypeInfo *type_info)
{
	Expr *expr = expr_new(EXPR_COMPOUND_LITERAL, type_info->loc);
	expr->expr_compound_literal.type_info = type_info;
	EXPECT_OR_RET(TOKEN_LBRACE, poisoned_expr);
	ASSIGN_EXPR_OR_RET(expr->expr_compound_literal.initializer, parse_initializer_list(c, NULL, 0), poisoned_expr);
	RANGE_EXTEND_PREV(expr);
	return expr;
}

/**
 * type_expression_with_path ::= TYPE_IDENT initializer_list?
 */
Expr *parse_type_expression_with_path(ParseContext *c, Path *path)
{
	TypeInfo *type;
	if (path)
	{
		type = type_info_new(TYPE_INFO_IDENTIFIER, path->loc);
		type->unresolved.path = path;
		type->unresolved.name = symstr(c);
		advance_and_verify(c, TOKEN_TYPE_IDENT);
		RANGE_EXTEND_PREV(type);
		ASSIGN_TYPE_OR_RET(type, parse_type_with_base(c, type), poisoned_expr);
		type->optional = try_consume(c, TOKEN_QUESTION);
	}
	else
	{
		ASSIGN_TYPE_OR_RET(type, parse_optional_type(c), poisoned_expr);
	}
	if (tok_is(c, TOKEN_LBRACE))
	{
		return parse_type_compound_literal_expr_after_type(c, type);
	}
	Expr *expr = expr_new(EXPR_TYPEINFO, type->loc);
	expr->type_expr = type;
	expr->type = type_typeinfo;
	if (type->resolve_status == RESOLVE_DONE) expr->resolve_status = RESOLVE_DONE;
	if (tok_is(c, TOKEN_SCOPE))
	{
		return parse_type_property_expr(c, expr);
	}
	return expr;
}


ParseRule rules[TOKEN_EOF + 1] = {
	[TOKEN_BOOL] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CHAR] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_ICHAR] =             { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_SHORT] =             { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_USHORT] =            { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_INT] =               { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_UINT] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_LONG] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_ULONG] =             { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_INT128] =            { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_UINT128] =           { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_SZ] =                { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_USZ] =               { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_IPTR] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_UPTR] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_FLOAT] =             { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_DOUBLE] =            { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_BFLOAT] =            { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_FLOAT16] =           { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_VOID] =              { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_TYPEID] =            { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_FAULT] =             { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_UNTYPEDLIST] =       { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_ANY] =               { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_QUESTION] =          { .prefix = NULL,                   .infix = parse_ternary_expr,   .prec = PREC_TERNARY },
	[TOKEN_QUESTQUEST] =        { .prefix = NULL,                   .infix = parse_orelse,         .prec = PREC_ORELSE },
	[TOKEN_ELVIS] =             { .prefix = NULL,                   .infix = parse_elvis_expr,     .prec = PREC_ORELSE },
	[TOKEN_PLUSPLUS] =          { .prefix = parse_unary_expr,       .infix = parse_post_unary,     .prec = PREC_CALL },
	[TOKEN_MINUSMINUS] =        { .prefix = parse_unary_expr,       .infix = parse_post_unary,     .prec = PREC_CALL },
	[TOKEN_LPAREN] =            { .prefix = parse_grouping_expr,    .infix = parse_call_expr,      .prec = PREC_CALL },
	[TOKEN_BANGBANG] =          { .prefix = parse_unary_expr,       .infix = parse_force_unwrap,   .prec = PREC_CALL },
	[TOKEN_LBRACKET] =          { .prefix = NULL,                   .infix = parse_subscript_expr, .prec = PREC_CALL },
	[TOKEN_LBRACE] =            { .prefix = parse_initializer_list, .infix = parse_generic_expr,   .prec = PREC_PRIMARY },
	[TOKEN_MINUS] =             { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_ADDITIVE },
	[TOKEN_PLUS] =              { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_ADDITIVE },
	[TOKEN_DIV] =               { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_MULTIPLICATIVE },
	[TOKEN_MOD] =               { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_MULTIPLICATIVE },
	[TOKEN_STAR] =              { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_MULTIPLICATIVE },
	[TOKEN_DOT] =               { .prefix = NULL,                   .infix = parse_access_expr,    .prec = PREC_CALL },
	[TOKEN_BANG] =              { .prefix = parse_unary_expr,       .infix = parse_rethrow_expr,   .prec = PREC_CALL },
	[TOKEN_BYTES] =             { .prefix = parse_bytes_expr,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_BIT_NOT] =           { .prefix = parse_unary_expr,       .infix = parse_throw_expr,     .prec = PREC_CALL },
	[TOKEN_BIT_XOR] =           { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_BIT },
	[TOKEN_BIT_OR] =            { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_BIT },
	[TOKEN_AMP] =               { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_BIT },
	[TOKEN_EQEQ] =              { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_NOT_EQUAL] =         { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_GREATER] =           { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_GREATER_EQ] =        { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_LESS] =              { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_LESS_EQ] =           { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_RELATIONAL },
	[TOKEN_SHL] =               { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_SHIFT },
	[TOKEN_SHR] =               { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_SHIFT },
	[TOKEN_TRUE] =              { .prefix = parse_bool,             .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_FALSE] =             { .prefix = parse_bool,             .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_NULL] =              { .prefix = parse_null,             .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_LENGTHOF] =          { .prefix = parse_lengthof,         .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_INTEGER] =           { .prefix = parse_integer,          .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_BUILTIN] =           { .prefix = parse_builtin,          .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CHAR_LITERAL] =      { .prefix = parse_char_lit,         .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_STRING] =            { .prefix = parse_string_literal,   .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_REAL] =              { .prefix = parse_double,           .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_OR] =                { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_OR },
	[TOKEN_CT_OR] =             { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_OR },
	[TOKEN_CT_CONCAT] =         { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ADDITIVE },
	[TOKEN_CT_CONCAT_ASSIGN] =  { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_AND] =               { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_AND },
	[TOKEN_CT_AND] =            { .prefix = parse_unary_expr,       .infix = parse_binary,         .prec = PREC_AND },
	[TOKEN_EQ] =                { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_PLUS_ASSIGN] =       { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_MINUS_ASSIGN] =      { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_MULT_ASSIGN] =       { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_MOD_ASSIGN] =        { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_DIV_ASSIGN] =        { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_BIT_XOR_ASSIGN] =    { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_BIT_AND_ASSIGN] =    { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_BIT_OR_ASSIGN] =     { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_SHR_ASSIGN] =        { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_SHL_ASSIGN] =        { .prefix = NULL,                   .infix = parse_binary,         .prec = PREC_ASSIGNMENT },
	[TOKEN_IDENT] =             { .prefix = parse_ident_start_expr, .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_TYPE_IDENT] =        { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_IDENT] =          { .prefix = parse_ct_ident,         .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CONST_IDENT] =       { .prefix = parse_identifier,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_CONST_IDENT] =    { .prefix = parse_ct_ident,         .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_TYPE_IDENT] =     { .prefix = parse_type_identifier,  .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_HASH_IDENT] =        { .prefix = parse_hash_ident,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_AT_IDENT] =          { .prefix = parse_identifier,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_ELLIPSIS] =          { .prefix = parse_splat,            .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_FN] =                { .prefix = parse_lambda,           .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_DEFINED] =        { .prefix = parse_ct_defined,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_EMBED] =          { .prefix = parse_ct_embed,         .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_EVAL] =           { .prefix = parse_ct_eval,          .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_FEATURE] =        { .prefix = parse_ct_feature,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_FEAT] =           { .prefix = parse_ct_feat,          .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_REFLECT] =        { .prefix = parse_ct_reflect,       .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_STRINGIFY] =      { .prefix = parse_ct_stringify,     .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_TERNARY] =        { .prefix = NULL,                   .infix = parse_ternary_expr,   .prec = PREC_TERNARY },
	[TOKEN_CT_TYPEFROM] =       { .prefix = parse_type_expr,        .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_TYPEOF] =         { .prefix = parse_type_expr,        .infix = NULL,                 .prec = PREC_NONE },
	[TOKEN_CT_VAARG] =          { .prefix = parse_vaarg,            .infix = NULL,                 .prec = PREC_NONE },
};
