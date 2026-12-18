#include "sema_internal.h"
#include "compiler_tests/benchmark.h"

static bool sema_check_valid_generic_const_param(SemaContext *context, SourceLocId loc, Type *type)
{
	type = type_flatten(type);
	bool is_enum_or_fault = type_kind_is_enum_or_fault(type->type_kind);
	if (!type_is_integer_or_bool_kind(type) && !is_enum_or_fault)
	{
		sema_error_at(context, loc, "Only integer, bool, fault and enum values may be generic arguments.");
		return false;
	}
	return true;
}

static inline void mangle_type_param(Type *type, bool mangled)
{
	type = type->canonical;
	if (mangled)
	{
		type_mangle_introspect_name_to_buffer(type);
	}
	else
	{
		scratch_buffer_append(type->name);
	}
}
static void sema_generate_parameter_suffix_to_scratch(Expr **params, bool mangled)
{
	scratch_buffer_clear();
	scratch_buffer_append(mangled ? "$" : "{");
	FOREACH_IDX(j, Expr *, param, params)
	{
		if (j != 0)
		{
			scratch_buffer_append(mangled ? "$" : ", ");
		}
		if (expr_is_const_typeid(param))
		{
			mangle_type_param(param->const_expr.typeid, mangled);
		}
		else
		{
			Type *type = param->type->canonical;
			if (type->type_kind == TYPE_TYPEDEF)
			{
				mangle_type_param(type, mangled);
				scratch_buffer_append(mangled ? "$" : ", ");
				type = type_flatten(type);
			}
			if (type == type_bool)
			{
				if (mangled)
				{
					scratch_buffer_append_char(param->const_expr.b ? 't' : 'f');
				}
				else
				{
					scratch_buffer_append(param->const_expr.b ? "true" : "false");
				}
			}
			else if (type->type_kind == TYPE_ENUM)
			{
				Decl *enumm = param->const_expr.enum_val;
				type_mangle_introspect_name_to_buffer(enumm->type->canonical);
				scratch_buffer_append(mangled ? "_" : ":");
				scratch_buffer_append(enumm->name);
			}
			else if (type->type_kind == TYPE_ANYFAULT)
			{
				Decl *fault = param->const_expr.fault;
				if (fault)
				{
					type_mangle_introspect_name_to_buffer(fault->type->canonical);
					scratch_buffer_append(mangled ? "_" : ":");
					scratch_buffer_append(fault->name);
				}
				else
				{
					scratch_buffer_append("null");
				}
			}
			else
			{
				char *maybe_neg = scratch_buffer_end_ptr();
				if (type->type_kind == TYPE_I128 || type->type_kind == TYPE_U128)
				{
					char *str = int_to_str(param->const_expr.ixx, 10, false);
					scratch_buffer_append(str);
				}
				else
				{
					if (type_is_signed(type))
					{
						scratch_buffer_append_signed_int((int64_t)param->const_expr.ixx.i.low);
					}
					else
					{
						scratch_buffer_append_unsigned_int(param->const_expr.ixx.i.low);
					}
				}
				if (mangled)
				{
					// Replace - with _
					if (maybe_neg[0] == '-') maybe_neg[0] = '_';
				}
			}
		}
	}
	scratch_buffer_append(mangled ? "$" : "}");
}


static bool sema_analyse_generic_module_contracts(SemaContext *c, Module *module, Decl *instance, Expr **contracts, SourceLocId param_loc, SourceLocId invocation_loc)
{
	ASSERT(contracts);
	FOREACH(Expr *, contract, contracts)
	{
		SemaContext temp_context;
		InliningSpan *old_span = c->inlined_at;
		InliningSpan new_span = { .prev = old_span, .loc = invocation_loc, .instance = instance };
		SemaContext *new_context = context_transform_for_eval(c, &temp_context, module->units[0]);
		Decl *old_generic_instance = new_context->generic_instance;
		InliningSpan *old_inlined_at = new_context->inlined_at;
		new_context->generic_instance = instance;
		new_context->inlined_at = &new_span;

		FOREACH(Expr *, expr, contract->contract_expr.decl_exprs->expression_list)
		{
			CondResult res = sema_check_comp_time_bool(new_context, expr);
			if (res == COND_MISSING) goto FAIL;
			if (res == COND_TRUE) continue;
			if (contract->contract_expr.comment)
			{
				sema_error_at(c, param_loc,
				              "Parameter(s) would violate constraint: %s.",
				              contract_to_message(contract, false));
			}
			else
			{
				sema_error_at(c, param_loc, "Parameter(s) failed validation: %s",
				              contract_to_message(contract, false));
			}
			FAIL:
			new_context->inlined_at = old_inlined_at;
			new_context->generic_instance = old_generic_instance;
			sema_context_destroy(&temp_context);
			return false;
		}
		new_context->inlined_at = old_inlined_at;
		new_context->generic_instance = old_generic_instance;
		sema_context_destroy(&temp_context);
	}
	return true;
}

static Type *sema_generic_param_type(SemaContext *context, Decl *generic, int index)
{
	FOREACH(Decl *, first, generic->unit->module->generic_sections)
	{
		if (first->generic_decl.id != generic->generic_decl.id) continue;
		TypeInfo *type_info = type_infoptrzero(first->generic_decl.parameters[index]->var.type_info);
		if (!type_info) continue;
		if (type_info->resolve_status != RESOLVE_DONE)
		{
			SemaContext c;
			sema_context_init(&c, first->unit);
			bool success = sema_resolve_type_info(&c, type_info, RESOLVE_TYPE_DEFAULT);
			sema_context_destroy(&c);
			if (!success) type_info_poison(type_info);
		}
		Type *type = type_info->type;
		if (!type_ok(type)) return type;
		if (IS_OPTIONAL(type_info))
		{
			type_info_poison(type_info);
			RETURN_VAL_SEMA_ERROR(poisoned_type, type_info, "The type may not be an optional.");
		}
		if (!sema_check_valid_generic_const_param(context, type_info->loc, type))
		{
			type_info_poison(type_info);
			return poisoned_type;
		}
		return type;
	}
	return NULL;
}

static Decl *generate_parameterized_identifier(SemaContext *context, Decl *generic, Decl *alias, Expr **params, Decl **param_decls, const char *suffix, const char *csuffix, SourceLocId
                                              invocation_loc, SourceLocId loc)
{
	Module *module = alias->unit->module;
	Decl *instance = NULL;
	int id = generic->generic_decl.id;
	if (!params)
	{
		FOREACH_IDX(i, Decl *, param, param_decls)
		{
			if (param->var.kind != VARDECL_CONST) continue;
			Type *type = sema_generic_param_type(context, generic, i);
			if (!type_ok(type)) return poisoned_decl;
			if (type && type->canonical != param->type->canonical)
			{
				sema_error_at(context, param->loc, "'%s' was inferred to be %s, but '%s' requires %s.", generic->generic_decl.parameters[i]->name,
				              type_quoted_error_string(param->type), alias->name, type_quoted_error_string(type));
				return poisoned_decl;
			}
		}
	}
	FOREACH(Decl *, g, alias->unit->module->generic_sections)
	{
		if (g->generic_decl.id != id) continue;
		FOREACH (Decl *, candidate, g->generic_decl.instances)
		{
			if (candidate->name == csuffix)
			{
				instance = candidate;
				goto FOUND;
			}
		}
	}
FOUND:;
	if (!instance)
	{
		DEBUG_LOG("Generate generic instance %s", csuffix);
		if (compiler.context.errors_found) return poisoned_decl;
		instance = decl_new(DECL_GENERIC_INSTANCE, csuffix, invocation_loc);
		Decl *root = context->generic_instance;
		if (root && root->decl_kind != DECL_GENERIC_INSTANCE) root = NULL;
		if (root)
		{
			if (root->instance_decl.spawn_root) root = declptr(root->instance_decl.spawn_root);
			if (++root->instance_decl.spawn_count > (int)compiler.build.max_generic_instances)
			{
				sema_error_at(context, invocation_loc, "This generic instantiation would create more than %u instances, it is probably recursive. You can change this limit using '--max-generic-instances'.", compiler.build.max_generic_instances);
				return poisoned_decl;
			}
			instance->instance_decl.spawn_root = declid(root);
		}
		FOREACH_IDX(i, Decl *, param_name, generic->generic_decl.parameters)
		{
			Decl *decl;
			Expr *param = params ? params[i] : copy_expr_single(param_decls[i]->var.init_expr);
			ASSERT_SPAN(param, param->expr_kind == EXPR_CONST);
			if (expr_is_const_typeid(param))
			{
				decl = decl_new_var(param_name->name, param->loc, NULL, VARDECL_PARAM_CT_TYPE);
			}
			else
			{
				ASSERT(param->expr_kind == EXPR_CONST);
				decl = decl_new_var(param_name->name, param->loc, NULL, VARDECL_CONST);
			}
			decl->var.init_expr = param;
			decl->unit = alias->unit;
			decl->resolve_status = RESOLVE_DONE;
			decl->type = param->type;
			vec_add(instance->instance_decl.params, decl);
		}
		instance->unit = alias->unit;
		Decl **copied = NULL;
		Decl **copied_cond = NULL;
		if (!suffix)
		{
			sema_generate_parameter_suffix_to_scratch(params, false);
			suffix = scratch_buffer_interned();
		}
		instance->instance_decl.name_suffix = suffix;
		instance->instance_decl.cname_suffix = csuffix;
		instance->instance_decl.id = id;
		FOREACH(Decl *, g, module->generic_sections)
		{
			if (g->generic_decl.id == generic->generic_decl.id)
			{
				vec_add(instance->instance_decl.templates, g);
				Decl **decls = g->generic_decl.decls;
				Decl **cond_decls = g->generic_decl.conditional_decls;
				decls = decls ? copy_decl_list_single_for_generic(decls, instance) : NULL;
				cond_decls = cond_decls ? copy_decl_list_single_for_generic(cond_decls, instance) : NULL;
				FOREACH(Decl *, d, decls) vec_add(copied, d);
				FOREACH(Decl *, d, cond_decls) vec_add(copied_cond, d);
			}
		}
		vec_add(generic->generic_decl.instances, instance);
		AnalysisStage stage = module->stage;
		ASSERT(stage > ANALYSIS_IMPORTS);
		if (compiler.context.errors_found) return poisoned_decl;

		// Check contracts
		FOREACH(Decl *, decl, module->generic_sections)
		{
			if (decl->generic_decl.id == generic->generic_decl.id)
			{
				Expr **requires = decl->generic_decl.requires;
				if (!requires) continue;
				copy_begin();
				Expr **contract = copy_exprlist_macro(requires);
				copy_end();
				SourceLoc param_loc = params ? extend_loc_with_token(sourcelocptr(params[0]->loc), sourcelocptr(VECLAST(params)->loc)) : extend_loc_with_token(sourcelocptr(param_decls[0]->loc), sourcelocptr(VECLAST(param_decls)->loc)); // NOLINT
				if (!sema_analyse_generic_module_contracts(context, module, instance, contract, make_loc(param_loc), invocation_loc))
				{
					decl_poison(instance);
					decl_poison(alias);
					return alias;
				}
			}
		}

		// Add all the normal top level declarations
		FOREACH(Decl *, decl, copied) unit_register_global_decl(decl->unit, decl);
		// Add all the conditional declarations
		FOREACH(Decl *, decl, copied_cond)
		{
			unit_register_optional_global_decl(decl->unit, decl);
			if (decl->decl_kind != DECL_ERASED) vec_add(copied, decl);
		}

		FOREACH(Decl *, decl, copied)
		{
			if (decl->unit->module->stage < ANALYSIS_METHODS_REGISTER) continue;
			if (!decl_is_fn_macro(decl)) continue;
			if (!decl->func_decl.type_parent) continue;
			SemaContext gen_context;
			sema_context_init(&gen_context, decl->unit);
			gen_context.generic_instance = instance;
			if (sema_analyse_method_register(&gen_context, decl) && decl->decl_kind != DECL_ERASED)
			{
				if (decl->decl_kind == DECL_MACRO)
				{
					vec_add(decl->unit->macro_methods, decl);
				}
				else
				{
					vec_add(decl->unit->methods, decl);
				}
			}
		}
		FOREACH(Decl *, decl, copied)
		{
			if (!decl_ok(decl)) continue;
			if (decl->unit->module->stage < ANALYSIS_DECLS) continue;
			if (decl->unit->module->stage <= ANALYSIS_DECLS_CHECK_GENERICS)
			{
				vec_add(compiler.context.unregistered_generic_decls, decl);
				continue;
			}
			SemaContext context_gen;
			sema_context_init(&context_gen, decl->unit);
			DynamicScope empty = { .depth = 0 };
			context_gen.active_scope = empty;
			if (sema_analyse_decl(&context_gen, decl))
			{
				context_gen.generic_instance = instance;
				sema_analyse_inner_func_ptr(&context_gen, decl);
				if (!decl_ok(decl)) continue;
				FOREACH(TypeInfo *, info, decl->unit->check_type_variable_array)
				{
					if (!sema_check_type_variable_array(&context_gen, info)) break;
				}
			}
			sema_context_destroy(&context_gen);
		}
		if (compiler.context.errors_found) return poisoned_decl;
		FOREACH(Decl *, decl, copied)
		{
			if (!decl_ok(decl)) continue;
			if (decl->unit->module->stage < ANALYSIS_FUNCTIONS) continue;
			SemaContext context_gen;
			switch (decl->decl_kind)
			{
				case DECL_FUNC:
					sema_context_init(&context_gen, decl->unit);
					analyse_func_body(&context_gen, decl);
					sema_context_destroy(&context_gen);
					break;
				default:
					break;
			}
		}
		if (compiler.context.errors_found) return poisoned_decl;
		FOREACH(Decl *, decl, copied)
		{
			if (decl->unit->module->stage < ANALYSIS_INTERFACE) continue;
			SemaContext context_gen;
			switch (decl->decl_kind)
			{
				case DECL_TYPEDEF:
				case DECL_STRUCT:
				case DECL_UNION:
				case DECL_ENUM:
				case DECL_BITSTRUCT:
					break;
				default:
					continue;
			}
			if (decl->interfaces)
			{
				sema_context_init(&context_gen, decl->unit);
				sema_check_interfaces(&context_gen, decl);
				sema_context_destroy(&context_gen);
			}
		}
		if (compiler.context.errors_found) return poisoned_decl;
	}
	Decl *symbol = sema_find_generic_instance(context, module, generic, instance, alias->name);
	if (!symbol)
	{
		sema_error_at(context, loc, "The generic '%s' does not exist for this parameterization.", alias->name);
		return poisoned_decl;
	}

	CompilationUnit *unit = symbol->unit;
	if (unit->module->stage < ANALYSIS_POST_REGISTER)
	{
		vec_add(unit->global_decls, symbol);
	}
	else
	{
		if (unit->module->stage > ANALYSIS_DECLS_CHECK_GENERICS)
		{
			if (!sema_analyse_decl(context, symbol)) return poisoned_decl;
		}
	}
	return symbol;

}

static void sema_note_generic_group(Decl *alias, Decl *generic)
{
	Module *module = alias->unit->module;
	int sections = 0;
	int decl_sections = 0;
	int names = 0;
	scratch_buffer_clear();
	FOREACH(Decl *, g, module->generic_sections)
	{
		if (g->generic_decl.id != generic->generic_decl.id) continue;
		sections++;
		decl_sections++;
		FOREACH(CompilationUnit *, unit, module->units)
		{
			if (unit->default_generic_section == g)
			{
				decl_sections--;
				break;
			}
		}
		FOREACH(Decl *, decl, g->generic_decl.decls)
		{
			if (!decl->name || (decl_is_fn_macro(decl) && decl->func_decl.type_parent)) continue;
			if (++names > 5) continue;
			if (names > 1) scratch_buffer_append(", ");
			scratch_buffer_printf("'%s'", decl->name);
		}
	}
	if (sections < 2 || !decl_sections || names < 2) return;
	if (names > 5) scratch_buffer_printf(" and %d more", names - 5);
	scratch_buffer_append(" share the generic parameter names (");
	FOREACH_IDX(i, Decl *, param, generic->generic_decl.parameters)
	{
		if (i) scratch_buffer_append(", ");
		scratch_buffer_append(param->name);
	}
	scratch_buffer_append(") and are always instantiated together. Using different parameter names will separate them.");
	sema_note_prev_at(alias->loc, "%s", scratch_buffer_to_string());
}

Decl *sema_analyse_parameterized_identifier(SemaContext *context, Path *decl_path, const char *name, SourceLocId loc,
                                            Expr **params, SourceLocId invocation_loc)
{
	Decl *alias = sema_resolve_parameterized_symbol(context, name, decl_path, loc);
	if (!alias) return poisoned_decl;
	ASSERT_AT(invocation_loc, alias->is_template && alias->generic_id);
	Decl *generic = declptr(alias->generic_id);
	if (compiler.generic_depth > MAX_GENERIC_DEPTH)
	{
		sema_error_at(context, invocation_loc, "Generic resolution of '%s' has become deeply nested, it was aborted after reaching %d recursions.", name, MAX_GENERIC_DEPTH);
		sema_note_generic_group(alias, generic);
		return poisoned_decl;
	}
	int parameter_count = vec_size(generic->generic_decl.parameters);
	ASSERT(parameter_count > 0);
	int count = vec_size(params);
	if (parameter_count != count)
	{
		if (!count)
		{
			sema_error_at(context, invocation_loc,
			              "'%s' requires generic arguments inside the '{}', did you forget them?", name, (int)parameter_count);

		}
		else
		{
			// 'Foo' expects 2 generic arguments, but you supplied 1, did you make a mistake?
			SourceLoc l = extend_loc_with_token(sourcelocptr(params[0]->loc), sourcelocptr(vectail(params)->loc));
			sema_error_at(context, make_loc(l),
			              "'%s' expects %d %s, but you supplied %d, did you make a mistake?",
			              name,
			              parameter_count,
			              parameter_count == 1 ? "argument" : "arguments",
			              vec_size(params));
		}
		return poisoned_decl;
	}
	FOREACH_IDX(i, Expr *, param, params)
	{
		Decl *param_decl = generic->generic_decl.parameters[i];
		bool is_type = param_decl->var.kind != VARDECL_CONST;
		Type *declared_type = is_type ? NULL : sema_generic_param_type(context, generic, i);
		if (!type_ok(declared_type)) return poisoned_decl;
		if (declared_type)
		{
			if (!sema_analyse_expr_rhs(context, declared_type, param, false, NULL, false)) return poisoned_decl;
		}
		else
		{
			if (!sema_analyse_expr_rvalue(context, param)) return poisoned_decl;
		}
		if (expr_is_const_typeid(param))
		{
			if (!is_type)
			{
				RETURN_VAL_SEMA_ERROR(poisoned_decl, param, "Expected a value, not a type, for parameter '%s'.", param_decl->name);
			}
			Type *type = param->const_expr.typeid;
			if (type_is_optional(type))
			{
				RETURN_VAL_SEMA_ERROR(poisoned_decl, param, "The generic type can never be an optional, please use only non-optional types.");
			}
			if (type_is_func_ptr(type) && !sema_resolve_type_decl(context, type->pointer)) return poisoned_decl;
		}
		else
		{
			if (is_type)
			{
				RETURN_VAL_SEMA_ERROR(poisoned_decl, param, "Expected a type, not a value, for parameter '%s'.", param_decl->name);
			}
			if (!sema_cast_const(param))
			{
				RETURN_VAL_SEMA_ERROR(poisoned_decl, param, "A constant value was expected for parameter '%s'", param_decl->name);
			}
			Type *type = param->type->canonical;
			if (type->type_kind == TYPE_TYPEDEF || type->type_kind == TYPE_CONSTSET) type = type_flatten(type);
			if (IS_OPTIONAL(param))
			{
				RETURN_VAL_SEMA_ERROR(poisoned_decl, param, "The parameter may never be an optional value.");
			}
			if (!sema_check_valid_generic_const_param(context, param->loc, type)) return poisoned_decl;
			ASSERT(expr_is_const(param));
		}
	}
	sema_generate_parameter_suffix_to_scratch(params, true);
	if (scratch_buffer_len() > MAX_GENERIC_SUFFIX)
	{
		sema_error_at(context, invocation_loc, "The generic declaration is too deeply nested and is possibly recursive.");
		return poisoned_decl;
	}
	const char *suffix = scratch_buffer_interned();
	return sema_generate_parameterized_identifier(context, generic, alias, params, NULL, NULL, suffix, invocation_loc, loc);
}

Decl *sema_generate_parameterized_identifier(SemaContext *context, Decl *generic, Decl *alias, Expr **params, Decl **param_decls, const char *suffix, const char *csuffix, SourceLocId
                                             invocation_loc, SourceLocId loc)
{
	// Only time the outermost instantiation, the nested ones are part of it.
	if (!compiler.build.collect_stats || compiler.stats.generic_depth)
	{
		return generate_parameterized_identifier(context, generic, alias, params, param_decls, suffix, csuffix, invocation_loc, loc);
	}
	compiler.stats.generic_depth++;
	BenchTime start = benchstart();
	Decl *decl = generate_parameterized_identifier(context, generic, alias, params, param_decls, suffix, csuffix, invocation_loc, loc);
	compiler.stats.generic_time += benchmark(start);
	compiler.stats.generic_depth--;
	return decl;
}
