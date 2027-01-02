// Copyright (c) 2020-2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "sema_internal.h"
#include "compiler_tests/benchmark.h"

static void parent_path(StringSlice *slice)
{
	for (int i = (int)slice->len - 1; i > 0; i--)
	{
		if (slice->ptr[i] == ':')
		{
			slice->len = i - 1;
			return;
		}
	}
	slice->len = 0;
}


void sema_analyse_pass_module_hierarchy(Module *module)
{
	const char *name = module->name->module;

	StringSlice slice = slice_from_string(name);
	// foo::bar::baz -> foo::bar
	parent_path(&slice);
	// foo -> return, no parent
	if (!slice.len) return;

	FOREACH(Module *, checked, compiler.context.module_list)
	{
		Path *checked_name = checked->name;
		if (checked_name->len != slice.len) continue;
		// Found the parent! We're done, we add this parent
		if (memcmp(checked_name->module, slice.ptr, slice.len) == 0)
		{
			module->parent_module = checked;
			return;
		}
	}
	// No match, so we create a synthetic module parent
	Path *path = path_create_from_string(slice.ptr, slice.len, module->name->loc);
	DEBUG_LOG("Creating parent module for %s: %s", module->name->module, path->module);
	Module *parent_module = compiler_find_or_create_module(path);
	module->parent_module = parent_module;
	sema_analyze_stage(parent_module, ANALYSIS_MODULE_HIERARCHY);
}


static Decl *sema_find_with_root(Decl **decls, const char *name, bool same_unit)
{
	FOREACH(Decl *, decl, decls)
	{
		if (decl->decl_kind == DECL_GROUP)
		{
			Decl *found = sema_find_with_root(decl->decls, name, same_unit);
			if (found) return found;
			continue;
		}
		if (decl->visibility == VISIBLE_LOCAL && !same_unit) continue;
		if (decl->name != name || decl->is_generic_extension) continue;
		if (decl_is_fn_macro(decl) && decl->func_decl.type_parent) continue;
		if (decl->is_feat_cond)
		{
			switch (sema_retain_conditional_feat(decl->unit, decl->attributes))
			{
				case BOOL_ERR: return poisoned_decl;
				case BOOL_TRUE: break;
				case BOOL_FALSE: continue;
			}
		}
		return decl;
	}
	return NULL;
}

static Decl *sema_find_with_section(Module *module, CompilationUnit *unit, Decl **sections, Decl *ref, Decl **generic_base_ref)
{
	const char *name = ref->generic_extend_decl.name;
	Decl *found_section = NULL;
	FOREACH(Decl *, section, sections)
	{
		bool same_unit = section->unit == unit;
		Decl *root = sema_find_with_root(section->generic_decl.decls, name, same_unit);
		if (!decl_ok(root)) return NULL;
		if (!root) root = sema_find_with_root(section->generic_decl.conditional_decls, name, same_unit);
		if (!decl_ok(root)) return NULL;
		if (!root) continue;
		if (found_section && found_section->generic_decl.id != section->generic_decl.id)
		{
			print_error_at(ref->generic_extend_decl.name_loc, "'%s' is ambiguous, it is declared in more than one generic group.", name);
			sema_note_prev_at(root->loc, "One declaration is here.");
			sema_note_prev_at((*generic_base_ref)->loc, "Another declaration is here.");
			return NULL;
		}
		if (!found_section)
		{
			found_section = section;
			*generic_base_ref = root;
		}
	}
	if (found_section) return found_section;

	// Figure out the error
	FOREACH(CompilationUnit *, u, module->units)
	{
		FOREACH(Decl *, d, u->generic_extending_decls)
		{
			Decl *first = d->decl_kind == DECL_GROUP ? VECLAST(d->decls) : d;
			if (first->name != name) continue;
			RETURN_PRINT_ERROR_AT(NULL, ref, "'%s' is a generic extension itself, refer to the generic declaration it is grouped with instead.", name);
		}
	}
	RETURN_PRINT_ERROR_AT(NULL, ref, "'%s' is not a generic declaration in this module.", name);
}

void sema_analyse_generic_groups(Module *module)
{
	Decl **sections = NULL;
	FOREACH(CompilationUnit *, unit, module->units)
	{
		if (unit->feat_attributes && sema_retain_conditional_feat(unit, unit->feat_attributes) != BOOL_TRUE)
		{
			vec_resize(unit->generic_extending_decls, 0);
			continue;
		}
		FOREACH(Decl *, section, unit->generic_decls) vec_add(sections, section);
	}
	Decl **with_sections = NULL;
	FOREACH(CompilationUnit *, unit, module->units)
	{
		FOREACH(Decl *, decl, unit->generic_extending_decls)
		{
			Decl *first = decl->decl_kind == DECL_GROUP ? VECLAST(decl->decls) : decl;
			Decl *root = NULL;
			Decl *section = sema_find_with_section(module, unit, sections, declptr(first->generic_ref), &root);
			if (section && root && first->visibility < root->visibility)
			{
				PRINT_ERROR_AT(first, "'%s' cannot have a higher visibility than '%s', which it is grouped with.", first->name, root->name);
				section = NULL;
			}
			vec_add(with_sections, section);
		}
	}
	int with_index = 0;
	FOREACH(CompilationUnit *, unit, module->units)
	{
		FOREACH(Decl *, decl, unit->generic_extending_decls)
		{
			Decl *section = with_sections[with_index++];
			if (!section) continue;
			Decl *first = decl->decl_kind == DECL_GROUP ? VECLAST(decl->decls) : decl;
			Decl ***list = first->is_cond ? &section->generic_decl.conditional_decls : &section->generic_decl.decls;
			if (decl->decl_kind != DECL_GROUP)
			{
				decl->unit = unit;
				decl->generic_id = declid(section);
				vec_add(*list, decl);
				continue;
			}
			FOREACH(Decl *, d, decl->decls)
			{
				d->unit = unit;
				d->generic_id = declid(section);
				vec_add(*list, d);
			}
		}
	}
}

void sema_analyse_pass_remove_feat_conditionals(Module *module)
{
	FOREACH(CompilationUnit *, unit, module->units)
	{
		if (unit->feat_attributes && sema_retain_conditional_feat(unit, unit->feat_attributes) != BOOL_TRUE)
		{
			vec_resize(unit->module_aliases, 0);
			vec_resize(unit->imports, 0);
			vec_resize(unit->global_decls, 0);
			vec_resize(unit->global_cond_decls, 0);
			int sections = vec_size(module->generic_sections);
			for (int i = 0; i < sections; i++)
			{
				Decl *decl = module->generic_sections[i];
				if (decl->unit == unit)
				{
					if (i != sections - 1)
					{
						module->generic_sections[i] = module->generic_sections[sections - 1];
					}
					i--;
					sections--;
					vec_pop(module->generic_sections);
				}
			}
			vec_resize(unit->ct_includes, 0);
		}
	}
}

void sema_analysis_pass_process_imports(Module *module)
{
	DEBUG_LOG("Pass: Set the top module '%s'.", module->name->module);

	Module *parent = module;
	while (parent->parent_module) parent = parent->parent_module;
	module->top_module = parent;

	DEBUG_LOG("Pass: Importing dependencies for files in module '%s'.", module->name->module);

	int total_import_count = 0;
	FOREACH(CompilationUnit *, unit, module->units)
	{
		// 1. Loop through each context in the module.
		DEBUG_LOG("Checking imports for %s.", unit->file->name);

		// 2. Loop through imports
		Decl **imports = unit->imports;
		int import_count = vec_size(imports);

		for (int i = 0; i < import_count; i++)
		{
			// 3. Begin analysis
			Decl *import = imports[i];
			ASSERT(import->resolve_status == RESOLVE_NOT_DONE);
			import->resolve_status = RESOLVE_RUNNING;
			// 4. Find the module.
			Path *path = import->import.path;

			for (int j = 0; j < i; j++)
			{
				if (imports[j]->import.path->module == path->module)
				{
					PRINT_ERROR_AT(import, "Module '%s' imported more than once, please remove one.", path->module);
					SEMA_NOTE(imports[j], "The previous one was here.");
					decl_poison(import);
					goto NEXT;
				}
			}

			Module *import_module = global_context_find_module(path->module);

			// 5. Do we find it?
			if (!import_module)
			{
				if (unit->if_attr)
				{
					unit->error_import = import;
					import_module = compiler_find_or_create_module(path);
					goto FOUND_MODULE;
				}
				PRINT_ERROR_AT(import, "No module named '%s' could be found, did you type the name right?", path->module);
				decl_poison(import);
				continue;
			}

			// 6. Importing itself is not allowed.
			if (import_module == module)
			{
				PRINT_ERROR_AT(import, "Importing the current module is not allowed, you need to remove it.");
				decl_poison(import);
				continue;
			}

FOUND_MODULE:
			// 7. Assign the module.
			DEBUG_LOG("* Import of %s.", path->module);
			import->import.module = import_module;
NEXT:;
		}
		FOREACH_IDX(idx, Decl *, alias_module,  unit->module_aliases)
		{
			Path *path = alias_module->module_alias_decl.alias_path;
			Module *import_module = global_context_find_module(path->module);

			// 5. Do we find it?
			if (!import_module)
			{
				if (unit->if_attr)
				{
					unit->error_import = alias_module;
					import_module = compiler_find_or_create_module(path);
					goto FOUND_ALIAS;
				}
				PRINT_ERROR_AT(path, "No module named '%s' could be found, did you type the name right?", path->module);
				continue;
			}
FOUND_ALIAS:
			alias_module->module_alias_decl.module = import_module;
			alias_module->resolve_status = RESOLVE_DONE;
			for (int i = 0; i < idx; i++)
			{
				if (unit->module_aliases[i]->name == alias_module->name)
				{
					PRINT_ERROR_AT(alias_module, "The module alias must be unique.");
					break;
				}
			}
			if (alias_module->attributes)
			{
				PRINT_ERROR_AT(alias_module->attributes[0], "Module aliases cannot have attributes.");
				break;
			}
		}
		total_import_count += import_count;
	}
	(void)total_import_count; // workaround for clang 13.0
	DEBUG_LOG("Pass finished processing %d import(s) with %d error(s).", total_import_count, compiler.context.errors_found);
}

static bool sema_check_if_implicit_generic(SemaContext *context, Decl *decl)
{
	if (!decl->func_decl.type_parent) return false;
	TypeInfo *typedecl = decl_find_method_target(decl);
	if (typedecl->resolve_status == RESOLVE_DONE)
	{
		CanonicalType *type = typedecl->type->canonical;
		return type_is_user_defined(type) && type->decl->is_template;
	}
	if (typedecl->kind == TYPE_INFO_IDENTIFIER && typedecl->subtype == TYPE_COMPRESSED_NONE)
	{
		Decl *d = sema_resolve_maybe_parameterized_symbol(context, typedecl->unresolved.name, typedecl->unresolved.path, typedecl->loc);
		return d && d->is_template; // NOLINT because apparently this is not checking for NULL!?
	}
	return false;
}

void unit_register_optional_global_decl(CompilationUnit *unit, Decl *decl)
{
	SemaContext context;
	sema_context_init(&context, unit);
	if (decl->is_templated) context.generic_instance = declptr(decl->instance_id);
	if (!decl->is_templated && decl_is_fn_macro(decl) && sema_check_if_implicit_generic(&context, decl))
	{
		unit_register_global_decl(unit, decl);
		sema_context_destroy(&context);
		return;
	}
	if (sema_decl_if_cond(&context, decl))
	{
		unit_register_global_decl(unit, decl);
	}
	else
	{
		decl->decl_kind = DECL_ERASED;
	}
	sema_context_destroy(&context);

}
INLINE void register_global_decls(CompilationUnit *unit, Decl **decls)
{
	FOREACH(Decl *, decl, decls)
	{
		unit_register_global_decl(unit, decl);
	}
	vec_resize(decls, 0);
}

INLINE File *sema_load_file(CompilationUnit *unit, Expr *filename)
{
	if (!expr_is_const_string(filename))
	{
		RETURN_PRINT_ERROR_AT(NULL, filename, "A compile time string was expected.");
	}
	const char *string = filename->const_expr.bytes.ptr;
	bool loaded;
	const char *error;
	char *path;
	char *name;
	if (file_path_is_relative(string) && file_namesplit(unit->file->full_path, &name, &path))
	{
		string = file_append_path(path, string);
	}
	File *file = source_file_load(string, &loaded, &error);
	if (!file)
	{
		print_error_at(filename->loc, "Failed to load file '%s': %s.", filename->const_expr.bytes.ptr, error);
		return NULL;
	}
	if (compiler.context.errors_found) return NULL;
	if (compiler.context.dep_context) dep_use_file(compiler.context.dep_context, file->full_path);
	return file;
}

static Decl **sema_load_include(CompilationUnit *unit, Decl *decl)
{
	if (compiler.build.trust_level < TRUST_INCLUDE)
	{
		RETURN_PRINT_ERROR_AT(NULL, decl, "'$include' not permitted, trust level must be set to '--trust=include' or '--trust=full' to permit it.");
	}
	FOREACH(Attr *, attr, decl->attributes)
	{
		if (attr->attr_kind != ATTRIBUTE_IF && attr->attr_kind != ATTRIBUTE_FEAT)
		{
			RETURN_PRINT_ERROR_AT(NULL, attr, "Invalid attribute for '$include'.");
		}
	}
	SemaContext context;
	sema_context_init(&context, unit);
	bool success = sema_analyse_ct_expr(&context, decl->include.filename);
	sema_context_destroy(&context);
	if (!success) return NULL;
	File *file = sema_load_file(unit, decl->include.filename);
	if (!file) return NULL;
	if (compiler.context.includes_used++ > MAX_INCLUDE_DIRECTIVES)
	{
		RETURN_PRINT_ERROR_AT(NULL, decl, "This $include would cause the maximum number of includes (%d) to be exceeded.", MAX_INCLUDE_DIRECTIVES);
	}
	return parse_include_file(file, unit);
}

static bool exec_arg_append_to_scratch(Expr *arg)
{
	ASSERT(expr_is_const(arg));
	switch (arg->const_expr.const_kind)
	{
		case CONST_FLOAT:
			scratch_buffer_append_double(arg->const_expr.fxx.f);
			return true;
		case CONST_INTEGER:
			scratch_buffer_append(int_to_str(arg->const_expr.ixx, 10, false));
			return true;
		case CONST_BOOL:
			scratch_buffer_append(arg->const_expr.b ? "true" : "false");
			return true;
		case CONST_REF:
			scratch_buffer_append(arg->const_expr.global_ref->name);
			return true;
		case CONST_FAULT:
			scratch_buffer_append(arg->const_expr.fault ? arg->const_expr.fault->name : "null");
		return true;
		case CONST_ENUM:
			scratch_buffer_append(arg->const_expr.enum_val->name);
			return true;
		case CONST_TYPEID:
			if (!arg->const_expr.typeid->name)
			{
				RETURN_PRINT_ERROR_AT(false, arg, "The type '%s' has no trivial name.",
				                      type_quoted_error_string(arg->const_expr.typeid));
			}
			scratch_buffer_append(arg->const_expr.typeid->name);
			return true;
		case CONST_STRING:
			scratch_buffer_append(arg->const_expr.bytes.ptr);
			return true;
		case CONST_POINTER:
			scratch_buffer_append_unsigned_int(arg->const_expr.ptr);
			return true;
		case CONST_BYTES:
		case CONST_INITIALIZER:
		case CONST_SLICE:
		case CONST_UNTYPED_LIST:
		case CONST_MEMBER:
		case CONST_REFLECTION:
			return false;
	}
	UNREACHABLE
}

static Decl **sema_run_exec(CompilationUnit *unit, Decl *decl)
{
	double bench = bench_mark();
	if (compiler.build.trust_level < TRUST_FULL)
	{
		RETURN_PRINT_ERROR_AT(NULL, decl, "'$exec' not permitted, trust level must be set to '--trust=full' to permit it.");
	}
	FOREACH(Attr *, attr, decl->attributes)
	{
		if (attr->attr_kind != ATTRIBUTE_IF && attr->attr_kind != ATTRIBUTE_FEAT)
		{
			RETURN_PRINT_ERROR_AT(NULL, attr, "Invalid attribute for '$exec'.");
		}
	}
	SemaContext context;
	sema_context_init(&context, unit);
	Expr *filename = decl->exec_decl.filename;
	bool success = sema_analyse_ct_expr(&context, filename);
	FOREACH(Expr *, arg, decl->exec_decl.args) success &= sema_analyse_ct_expr(&context, arg);
	Expr *stdin_expr = decl->exec_decl.stdin_string;
	if (stdin_expr) success &= sema_analyse_ct_expr(&context, stdin_expr);
	sema_context_destroy(&context);
	if (!success) return NULL;
	if (!expr_is_const_string(filename))
	{
		RETURN_PRINT_ERROR_AT(NULL, filename, "A filename was expected as the first argument to '$exec'.");
	}
	const char *stdin_string = NULL;
	if (stdin_expr)
	{
		if (!expr_is_const_string(stdin_expr)) RETURN_PRINT_ERROR_AT(NULL, stdin_expr, "Expected the stdin parameter to be a compile time string.");
		stdin_string = stdin_expr->const_expr.bytes.ptr;
	}
	scratch_buffer_clear();
	const char *file_str = filename->const_expr.bytes.ptr;
	bool c3_script = str_has_suffix(file_str, ".c3");
	const char *old_dir;
	const char *script_dir;
	const char *exec_dir;

	setup_exec_paths(&old_dir, &script_dir, &exec_dir);
	if (!c3_script)
	{
		scratch_buffer_append(file_str);
		scratch_buffer_append(" ");
	}
	FOREACH_IDX(i, Expr *, arg, decl->exec_decl.args)
	{
		if (i) scratch_buffer_append(" ");
		ASSERT(expr_is_const(arg));
		if (!exec_arg_append_to_scratch(arg))
		{
			RETURN_PRINT_ERROR_AT(NULL, arg, "Bytes, initializers and member references may not be used as arguments.");
		}
	}
	File *file;
	if (c3_script)
	{
		const char *args = scratch_buffer_copy();
		if (!str_eq(script_dir, exec_dir))
		{
			scratch_buffer_clear();
			scratch_buffer_append(script_dir);
			scratch_buffer_append("/");
			scratch_buffer_append(file_str);
			file_str = scratch_buffer_copy();
		}
		dir_change(exec_dir);
		file = compile_and_invoke(file_str, args, stdin_string, 0);
	}
	else
	{
		dir_change(exec_dir);
		const char *command = scratch_buffer_to_string();
		scratch_buffer_push();
		char *output = execute_cmd(command, false, stdin_string, 0);
		file = source_file_text_load(command, output);
		scratch_buffer_pop();
	}
	success = dir_change(old_dir);
	if (!success)
	{
		RETURN_PRINT_ERROR_AT(NULL, decl, "Failed to return to the original directory after changing to exec dir '%s'", compiler.build.exec_dir);
	}
	if (compiler.context.includes_used++ > MAX_INCLUDE_DIRECTIVES)
	{
		RETURN_PRINT_ERROR_AT(NULL, decl, "This $include would cause the maximum number of includes (%d) to be exceeded.", MAX_INCLUDE_DIRECTIVES);
	}
	compiler.exec_time += bench_mark() - bench;
	return parse_include_file(file, unit);
}


static Decl **sema_interpret_expand(CompilationUnit *unit, Decl *decl)
{
	FOREACH(Attr *, attr, decl->attributes)
	{
		if (attr->attr_kind != ATTRIBUTE_IF && attr->attr_kind != ATTRIBUTE_FEAT)
		{
			RETURN_PRINT_ERROR_AT(NULL, attr, "Invalid attribute for '$expand'.");
		}
	}
	SemaContext context;
	sema_context_init(&context, unit);
	Expr *string = decl->expand_decl;
	bool success = sema_analyse_ct_expr(&context, string);
	sema_context_destroy(&context);
	if (!success) return NULL;
	if (!expr_is_const_string(string))
	{
		RETURN_PRINT_ERROR_AT(NULL, string, "Expected a constant string for '$expand'.");
	}
	scratch_buffer_clear();
	SourceLoc* loc = sourcelocptr(string->loc);
	scratch_buffer_printf("%s.%d", unit->file->full_path, loc->row, loc->col);
	File *file = source_file_text_load(scratch_buffer_to_string(), str_copy(string->const_expr.bytes.ptr, string->const_expr.bytes.len));
	ParseContext parse_context = { .tok = TOKEN_INVALID_TOKEN };
	ParseContext *c = &parse_context;
	c->unit = unit;
	return parse_include_file(file, unit);
}

INLINE void register_includes(CompilationUnit *unit, Decl **decls)
{
	DepContext *dep_context = compiler.context.dep_context;
	DependenceNode *previous_user = dep_context ? dep_begin(dep_context, dep_add_unit(dep_context, unit)) : NULL;
	FOREACH(Decl *, include, decls)
	{
		Decl **include_decls;
		switch (include->decl_kind)
		{
			case DECL_CT_EXEC:
				include_decls = sema_run_exec(unit, include);
				break;
			case DECL_CT_INCLUDE:
				include_decls = sema_load_include(unit, include);
				break;
			case DECL_CT_EXPAND:
				include_decls = sema_interpret_expand(unit, include);
				break;
			default:
				UNREACHABLE_VOID
		}
		FOREACH(Decl *, decl, include_decls)
		{
			if (decl->is_cond)
			{
				vec_add(unit->global_cond_decls, decl);
			}
			else
			{
				unit_register_global_decl(unit, decl);
			}
		}
	}
	if (dep_context) dep_end(dep_context, previous_user);
}

static void sema_process_includes(CompilationUnit *unit)
{
	while (1)
	{
		Decl **includes = unit->ct_includes;
		if (!includes) break;
		DEBUG_LOG("Processing includes in %s.", unit->file->name);
		unit->ct_includes = NULL;
		register_includes(unit, includes);
	}
}

void sema_analysis_pass_register_global_declarations(Module *module)
{
	DEBUG_LOG("Pass: Register globals for module '%s'.", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		if (unit->if_attr) continue;
		ASSERT(!unit->ct_includes);
		unit->module = module;
		DEBUG_LOG("Processing %s.", unit->file->name);
		register_global_decls(unit, unit->global_decls);
	}
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_process_includes(Module *module)
{
	DEBUG_LOG("Pass: Process includes for module '%s'.", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		// Process all includes
		sema_process_includes(unit);
		ASSERT(vec_size(unit->ct_includes) == 0);
	}

	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}


void sema_analysis_pass_process_methods(Module *module)
{
	DEBUG_LOG("Pass: Process methods register for module '%s'.", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		int size_before = vec_size(unit->methods_to_register);
		FOREACH(Decl *, method, unit->methods_to_register)
		{
			TypeInfo *parent_type_info = decl_find_method_target(method);
			if (sema_unresolved_type_is_generic(&context, parent_type_info))
			{
				vec_add(compiler.context.unregistered_method_specializations, method);
				continue;
			}
			if (sema_analyse_method_register(&context, method))
			{
				if (method->decl_kind == DECL_MACRO)
				{
					vec_add(unit->macro_methods, method);
				}
				else
				{
					vec_add(unit->methods, method);
				}
			}
		}
		sema_context_destroy(&context);
		ASSERT(size_before == vec_size(unit->methods_to_register));
		vec_resize(unit->methods_to_register, 0);
	}

	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

/*
 * A specialization is a generic method like:
 * fn int Foo{int}.bar(&self) { ... }
 * That is, the method parent is a generic instantiation.
 */
void sema_analysis_pass_process_method_specialization(void)
{
	DEBUG_LOG("Pass: Process method specializations");
	SemaContext context;
	CompilationUnit *unit = NULL;
	FOREACH(Decl *, method, compiler.context.unregistered_method_specializations)
	{
		CompilationUnit *method_unit = method->unit;
		if (method_unit != unit)
		{
			if (unit) sema_context_destroy(&context);
			unit = method_unit;
			sema_context_init(&context, unit);
		}
		if (sema_analyse_method_register(&context, method))
		{
			if (method->decl_kind == DECL_MACRO)
			{
				vec_add(unit->macro_methods, method);
			}
			else
			{
				vec_add(unit->methods, method);
			}
		}
	}
	if (unit) sema_context_destroy(&context);
	vec_resize(compiler.context.unregistered_method_specializations, 0);
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

/*
 * Late generic declarations are processed here
 */
void sema_analysis_pass_process_late_generics(void)
{
	DEBUG_LOG("Pass: Process late generics");
	SemaContext context;
	CompilationUnit *unit = NULL;
	Decl **late_generics;
	while ((late_generics = compiler.context.unregistered_generic_decls) != NULL)
	{
		compiler.context.unregistered_generic_decls = NULL;
		FOREACH(Decl *, generic, late_generics)
		{
			CompilationUnit *generic_unit = generic->unit;
			if (generic_unit != unit)
			{
				if (unit) sema_context_destroy(&context);
				unit = generic_unit;
				sema_context_init(&context, unit);
			}
			if (!sema_analyse_decl(&context, generic)) continue;
			sema_analyse_inner_func_ptr(&context, generic);
		}
	}
	if (unit) sema_context_destroy(&context);
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_register_conditional_units_and_decls(Module *module)
{
	DEBUG_LOG("Pass: Register conditional units for %s", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		// All ct_includes should already be registered.
		ASSERT(!unit->ct_includes);

		Attr *if_attr = unit->if_attr;
		if (!if_attr && !unit->attr_links) continue;

		SemaContext context;
		sema_context_init(&context, unit);
		if (!if_attr) goto CHECK_LINK;
		SEMA_DEPRECATED(if_attr, "Top declaration '@if' is deprecated, please use '@feat' instead.");
		if (vec_size(if_attr->exprs) != 1)
		{
			PRINT_ERROR_AT(if_attr, "Expected one parameter.");
			goto FAIL_CONTEXT;
		}
		Expr *expr = if_attr->exprs[0];
		DepContext *dep_context = compiler.context.dep_context;
		DependenceNode *previous_user = dep_context ? dep_begin(dep_context, dep_add_unit(dep_context, unit)) : NULL;
		if (!sema_analyse_ct_expr(&context, expr)) goto FAIL_CONTEXT;
		if (dep_context) dep_end(dep_context, previous_user);
		if (!sema_cast_const(expr) || expr->type->canonical != type_bool)
		{
			PRINT_ERROR_AT(expr, "Expected a constant boolean expression.");
			goto FAIL_CONTEXT;
		}
		if (!expr->const_expr.b)
		{
			vec_resize(unit->global_decls, 0);
			vec_resize(unit->global_cond_decls, 0);
			FOREACH(Decl *, decl, module->generic_sections)
			{
				if (decl->unit == unit)
				{
					vec_resize(decl->generic_decl.conditional_decls, 0);
					vec_resize(decl->generic_decl.decls, 0);
				}
			}
			vec_resize(unit->ct_includes, 0);
			sema_context_destroy(&context);
			continue;
		}
CHECK_LINK:
		if (!unit->attr_links) goto RELEASE_CONTEXT;
		FOREACH(Attr*,  attr, unit->attr_links)
		{
			Expr **exprs = attr->exprs;
			int args = vec_size(exprs);
			ASSERT(args > 0 && "Should already have been checked.");
			Expr *cond = args > 1 ? attr->exprs[0] : NULL;
			if (cond && !sema_analyse_expr_rvalue(&context, cond)) goto FAIL_CONTEXT;
			bool start = cond && expr_is_const_bool(cond) ? 1 : 0;
			bool add = start == 0 ? true : cond->const_expr.b;
			for (int i = start; i < args; i++)
			{
				Expr *string = attr->exprs[i];
				if (!sema_analyse_expr_rvalue(&context, string)) goto FAIL_CONTEXT;
				if (!expr_is_const_string(string))
				{
					PRINT_ERROR_AT(string, "Expected a constant string here, usage is: "
					                       "'@link([cond1, ]link1, link2, ...)'.");
					goto FAIL_CONTEXT;
				}
				if (add)
				{
					vec_add(unit->links, string->const_expr.bytes.ptr);
				}
			}
		}
RELEASE_CONTEXT:
		sema_context_destroy(&context);
		if (unit->error_import)
		{
			Decl *import = unit->error_import;
			switch (import->decl_kind)
			{
				case DECL_IMPORT:
					PRINT_ERROR_AT(import, "No module named '%s' could be found, did you type the name right?", import->import.path->module);
					continue;
				case DECL_ALIAS_PATH:
					PRINT_ERROR_AT(import->module_alias_decl.alias_path, "No module named '%s' could be found, did you type the name right?", import->module_alias_decl.alias_path->module);
					continue;
				default:
					UNREACHABLE_VOID;
			}
		}
		register_global_decls(unit, unit->global_decls);
		// There may be includes, add those.
		sema_process_includes(unit);
		continue;
FAIL_CONTEXT:
		sema_context_destroy(&context);
		break;
	}
	DEBUG_LOG("Pass: Register conditional declarations for module '%s'.", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		unit->module = module;
		DEBUG_LOG("Processing %s.", unit->file->name);
		RETRY:;
		Decl **decls = unit->global_cond_decls;
		FOREACH(Decl *, decl, decls)
		{
			unit_register_optional_global_decl(unit, decl);
		}
		vec_resize(decls, 0);
		RETRY_INCLUDES:
		decls = unit->ct_includes;
		unit->ct_includes = NULL;
		register_includes(unit, decls);
		if (unit->ct_includes) goto RETRY_INCLUDES;

		// We might have gotten more declarations.
		if (vec_size(unit->global_cond_decls) > 0) goto RETRY;
	}
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_ct_assert(Module *module)
{
	DEBUG_LOG("Pass: $assert checks %s", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		DepContext *dep_context = compiler.context.dep_context;
		DependenceNode *previous_user = dep_context ? dep_begin(dep_context, dep_add_unit(dep_context, unit)) : NULL;
		bool success = true;
		FOREACH(Decl *, assert, context.unit->ct_asserts)
		{
			if (!sema_analyse_ct_assert_stmt(&context, assert->ct_assert_decl))
			{
				success = false;
				break;
			}
		}
		if (dep_context) dep_end(dep_context, previous_user);
		sema_context_destroy(&context);
		if (!success) break;
	}
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_ct_echo(Module *module)
{
	DEBUG_LOG("Pass: $echo checks %s", module->name->module);
	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		DepContext *dep_context = compiler.context.dep_context;
		DependenceNode *previous_user = dep_context ? dep_begin(dep_context, dep_add_unit(dep_context, unit)) : NULL;
		bool success = true;
		FOREACH(Decl *, echo, context.unit->ct_echos)
		{
			if (!sema_analyse_ct_echo_stmt(&context, echo->ct_echo_decl))
			{
				success = false;
				break;
			}
		}
		if (dep_context) dep_end(dep_context, previous_user);
		sema_context_destroy(&context);
		if (!success) break;
	}
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

bool analyse_func_body(SemaContext *context, Decl *decl)
{
	if (!decl->func_decl.body) return true;
	if (decl->is_extern)
	{
		SEMA_ERROR(decl, "'extern' functions should never have a body.");
		return decl_poison(decl);
	}

	// Don't analyse functions that are tests / benchmarks if not included
	if (decl_skip_benchtest_function(decl)) return true;

	if (!compiler.build.collect_stats)
	{
		if (!sema_analyse_function_body(context, decl, 0)) return decl_poison(decl);
		return true;
	}
	// Bodies of new generic instances are analysed while analysing the body that uses them,
	// so subtract the time spent in nested bodies to get the time for this body alone.
	double outer_nested_time = compiler.stats.nested_analysis_time;
	compiler.stats.nested_analysis_time = 0;
	// Analysing a generic function body is part of the generic instantiation time.
	bool is_generic = decl->is_templated && !compiler.stats.generic_depth;
	if (is_generic) compiler.stats.generic_depth++;
	BenchTime start = benchstart();
	bool success = sema_analyse_function_body(context, decl, 0);
	double elapsed = benchmark(start);
	if (is_generic)
	{
		compiler.stats.generic_depth--;
		compiler.stats.generic_time += elapsed;
	}
	if (compiler.build.collect_stats_lists)
	{
		vec_add(compiler.stats.function_analysis_times, ((FunctionAnalysisTime) { .decl = decl, .time = elapsed - compiler.stats.nested_analysis_time }));
	}
	compiler.stats.nested_analysis_time = outer_nested_time + elapsed;
	if (!success) return decl_poison(decl);
	return true;
}

void sema_analyse_inner_func_ptr(SemaContext *c, Decl *decl)
{
	Type *inner;
	switch (decl->decl_kind)
	{
		case DECL_TYPEDEF:
			inner = decl->distinct->type;
			break;
		case DECL_TYPE_ALIAS:
			inner = decl->type->canonical;
			break;
		default:
			return;
	}
	if (inner->type_kind != TYPE_FUNC_PTR) return;
	Type *func = inner->pointer;
	ASSERT(func->type_kind == TYPE_FUNC_RAW);
	if (!sema_resolve_type_decl(c, func)) decl_poison(decl);
}

INLINE void sema_analyse_weak_decls(SemaContext *context, Decl **decls)
{
	FOREACH(Decl *, decl, decls)
	{
		ASSERT(decl->resolve_status == RESOLVE_NOT_DONE);
		Decl *replacement = decl->replacement;
		while (replacement && replacement->replacement) replacement = replacement->replacement;
		if (!replacement || !decl_ok(replacement)) continue;
		// If the replacement is not in an interface or not weak
		// then everything is fine, otherwise we get ambiguous resolution
		if (replacement->is_weak && !replacement->unit->is_interface_file)
		{
			SEMA_ERROR(replacement, "The symbol '%s' matches multiple @weak declarations. Remove @weak from one of them to disambiguate.", replacement->name);
			SEMA_NOTE(decl, "The other declaration was here.");
			return;
		}
		if (!sema_analyse_decl(context, decl)) continue;
		decl->replacement = NULL;
		sema_compare_weak_decl(context, decl, replacement);
		decl->decl_kind = DECL_ERASED;
	}
}

INLINE void sema_analyse_decls(SemaContext *context, Decl **decls)
{
	int count = vec_size(decls);
	for (int i = 0; i < count; i++)
	{
		Decl *decl = decls[i];
		if (decl->replacement)
		{
			count--;
			decls[i] = decls[count];
			vec_resize(decls, count);
			i--;
			continue;
		}
		sema_analyse_decl(context, decl);
	}
}

void sema_analysis_pass_decls(Module *module)
{
	DEBUG_LOG("Pass: Decl analysis %s", module->name->module);

	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		context.active_scope = (DynamicScope) {
					.depth = 0,
					.label_start = 0,
					.current_local = 0, };
		sema_analyse_decls(&context, unit->attributes);
		sema_analyse_decls(&context, unit->enums);
		FOREACH(Decl *, decl, unit->types)
		{
			if (decl->replacement) continue;
			sema_analyse_decl(&context, decl);
			sema_analyse_inner_func_ptr(&context, decl);
		}
		sema_analyse_decls(&context, unit->macros);
		sema_analyse_decls(&context, unit->methods);
		sema_analyse_decls(&context, unit->macro_methods);
		sema_analyse_decls(&context, unit->vars);
		sema_analyse_decls(&context, unit->functions);
		if (unit->main_function && unit->main_function->is_synthetic)
		{
			sema_analyse_decl(&context, unit->main_function);
		}
		sema_analyse_decls(&context, unit->aliases);
		FOREACH(TypeInfo *, info, unit->check_type_variable_array)
		{
			sema_check_type_variable_array(&context, info);
		}
		sema_context_destroy(&context);
	}
	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_lambda(Module *module)
{
	DEBUG_LOG("Extra pass: Lambda analysis %s", module->name->module);

	while (vec_size(module->lambdas_to_evaluate))
	{
		Decl *lambda = VECLAST(module->lambdas_to_evaluate);
		CompilationUnit *unit = lambda->unit;
		SemaContext context;
		sema_context_init(&context, unit);
		vec_pop(module->lambdas_to_evaluate);
		// It is an alias if it turned out to equal another lambda.
		if (analyse_func_body(&context, lambda) && lambda->decl_kind == DECL_FUNC)
		{
			vec_add(unit->lambdas, lambda);
		}
		sema_context_destroy(&context);
	}

	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

static bool sema_check_interface(SemaContext *context, Decl *decl, TypeInfo *interface_type, TypeInfo *original_type)
{
	Decl *interface = interface_type->type->canonical->decl;
	FOREACH(Decl *, method, interface->interface_methods)
	{
		Decl *matching_method = sema_decl_stack_resolve_symbol(method->name);
		if (!matching_method)
		{
			if (method->func_decl.attr_optional) continue;
			if (interface_type != original_type)
			{
				RETURN_SEMA_ERROR(original_type,
				                  "'%s' was not fully implemented, the required method '%s' of interface '%s' needs to be implemented, did you forget it?",
				                  original_type->type->canonical->decl->name, method->name, interface->name);
			}
			RETURN_SEMA_ERROR(original_type,
			                  "'%s' was not fully implemented, the required method '%s' needs to be implemented, did you forget it?",
			                  interface->name, method->name);
		}
		if (matching_method->decl_kind != DECL_FUNC)
		{
			if (method->func_decl.attr_optional) continue;
			RETURN_SEMA_ERROR(matching_method, "'%s' was not fully implemented, it requires '%s' to be a function marked '@dynamic'.",
					   interface->name, method->name);
		}
		if (!matching_method->func_decl.attr_dynamic)
		{
			SEMA_ERROR(matching_method, "'%s(...)' must be marked '@dynamic' as it matches the method '%s' in interface '%s'.",
					   method->name, method->name, interface->name);
			SEMA_NOTE(method, "Here is the interface method to implement.");
			return false;
		}
	}
	FOREACH(TypeInfo *, parent_interface, interface->interfaces)
	{
		if (!sema_check_interface(context, decl, parent_interface, original_type)) return false;
	}
	return true;
}
bool sema_check_interfaces(SemaContext *context, Decl *decl)
{
	Decl **store = sema_decl_stack_store();
	Decl *add = decl;
	while (add->is_substruct)
	{
		Type *inner_type = add->decl_kind == DECL_STRUCT ? add->strukt.members[0]->type->canonical : type_inline(add->type);
		if (type_is_user_defined(inner_type))
		{
			add = inner_type->decl;
			if (!add->method_table) continue;
			FOREACH(Decl *, f, add->method_table->methods)
			{
				if (f->func_decl.attr_dynamic) sema_decl_stack_push(f);
			}
		}
		else
		{
			FOREACH (Decl *, f, compiler.context.method_extension_list)
			{
				if (!f->func_decl.attr_dynamic) continue;
				if (type_infoptr(f->func_decl.type_parent)->type->canonical != inner_type) continue;
				sema_decl_stack_push(f);
			}
			break;
		}
	}
	sema_add_methods_to_decl_stack(decl);
	FOREACH(TypeInfo *, interface_type, decl->interfaces)
	{
		if (!sema_check_interface(context, decl, interface_type, interface_type))
		{
			sema_decl_stack_restore(store);
			return false;
		}
	}
	sema_decl_stack_restore(store);
	return true;
}

void sema_analysis_pass_interface_and_weak_sym(Module *module)
{
	DEBUG_LOG("Pass: Interface/weak analysis %s", module->name->module);

	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		FOREACH(Decl *, decl, unit->types)
		{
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
				sema_check_interfaces(&context, decl);
			}
		}
		sema_analyse_weak_decls(&context, unit->weak_symbols_skipped);
		vec_resize(unit->weak_symbols_skipped, 0);
		sema_context_destroy(&context);
	}

	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}

void sema_analysis_pass_functions(Module *module)
{
	DEBUG_LOG("Pass: Function analysis %s", module->name->module);

	FOREACH(CompilationUnit *, unit, module->units)
	{
		SemaContext context;
		sema_context_init(&context, unit);
		FOREACH(Decl *, method, unit->methods)
		{
			analyse_func_body(&context, method);
		}
		FOREACH(Decl *, func, unit->functions)
		{
			analyse_func_body(&context, func);
		}
		if (unit->main_function && unit->main_function->is_synthetic) analyse_func_body(&context, unit->main_function);
		sema_context_destroy(&context);
	}

	DEBUG_LOG("Pass finished with %d error(s).", compiler.context.errors_found);
}
