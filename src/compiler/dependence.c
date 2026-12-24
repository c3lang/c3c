// Copyright (c) 2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include "compiler_internal.h"

struct DependenceNode_
{
	const char *file;
	int visit;
	DependenceNode **uses;
};

typedef struct
{
	const char *name;
	DependenceNode *node;
} DependenceObject;

struct DepContext_
{
	HTable nodes;
	DependenceObject *objects;
	int visit;
	DependenceNode *user;
};

DepContext *dep_context_new(void)
{
	DepContext *context = CALLOCS(DepContext);
	htable_init(&context->nodes, 0x10000);
	return context;
}

static DependenceNode *dep_get_node(DepContext *context, void *key)
{
	DependenceNode *node = htable_get(&context->nodes, key);
	if (node) return node;
	node = CALLOCS(DependenceNode);
	htable_set(&context->nodes, key, node);
	return node;
}

static void dep_add(DependenceNode *user, DependenceNode *used)
{
	ASSERT(user && used);
	vec_add(user->uses, used);
}

static DependenceNode *dep_file_node(DepContext *context, const char *path)
{
	DependenceNode *node = dep_get_node(context, (void *)path);
	node->file = path;
	return node;
}

DependenceNode *dep_add_unit(DepContext *context, CompilationUnit *unit)
{
	DependenceNode *node = dep_get_node(context, unit);
	if (node->uses || unit->file->kind != FILE_KIND_SOURCE) return node;
	dep_add(node, dep_file_node(context, unit->file->full_path));
	if (unit->module->extname)
	{
		FOREACH(CompilationUnit *, other, unit->module->units) dep_add(node, dep_add_unit(context, other));
	}
	return node;
}

static DependenceNode *dep_instance_node(DepContext *context, Decl *instance)
{
	return dep_get_node(context, &instance->instance_decl);
}

DependenceNode *dep_add_decl(DepContext *context, Decl *decl)
{
	ASSERT(decl->unit);
	DependenceNode *node = dep_get_node(context, decl);
	if (node->uses) return node;
	dep_add(node, dep_add_unit(context, decl->unit));
	return node;
}

DependenceNode *dep_add_body(DepContext *context, Decl *func)
{
	DependenceNode *node = dep_get_node(context, &func->func_decl);
	if (!node->uses) dep_add(node, dep_add_decl(context, func));
	return node;
}

DependenceNode *dep_begin(DepContext *context, DependenceNode *user)
{
	DependenceNode *previous = context->user;
	context->user = user;
	return previous;
}

void dep_end(DepContext *context, DependenceNode *previous)
{
	context->user = previous;
}

void dep_use(DepContext *context, Decl *decl)
{
	if (!context->user || !decl->unit) return;
	dep_add(context->user, dep_add_decl(context, decl));
}

void dep_use_generated(DepContext *context, Decl *decl)
{
	if (context->user) dep_add(dep_add_decl(context, decl), context->user);
}

void dep_use_instance(DepContext *context, SemaContext *sema_context, Decl *instance)
{
	DependenceNode *node = dep_instance_node(context, instance);
	dep_add(node, context->user ? context->user : dep_add_unit(context, sema_context->unit));
	if (sema_context->generic_instance) dep_add(node, dep_instance_node(context, sema_context->generic_instance));
}

void dep_use_file(DepContext *context, const char *path)
{
	if (context->user)
	{
		dep_add(context->user, dep_file_node(context, path));
		return;
	}
	vec_add(compiler.build.input_files, path);
}

void dep_add_live(DepContext *context, Module *module, Decl *decl)
{
	ASSERT(module);
	DependenceNode *node = dep_get_node(context, module);
	if (!node->uses)
	{
		FOREACH(CompilationUnit *, unit, module->units) dep_add(node, dep_add_unit(context, unit));
		if (compiler.context.panic_var) dep_add(node, dep_add_decl(context, compiler.context.panic_var));
	}
	if (!decl->unit) return;
	dep_add(node, dep_add_decl(context, decl));
	if (decl->decl_kind == DECL_FUNC) dep_add(node, dep_add_body(context, decl));
	if (decl->is_templated) dep_add(node, dep_instance_node(context, declptr(decl->instance_id)));
}

void dep_add_object(DepContext *context, Module *module, const char *name)
{
	ASSERT(module);
	DependenceNode *node = dep_get_node(context, module);
	if (!node->uses) return;
	vec_add(context->objects, ((DependenceObject) { .name = name, .node = node }));
}

static void dep_collect(DepContext *context, DependenceNode *node, const char ***files_ref)
{
	DependenceNode **pending = NULL;
	vec_add(pending, node);
	while (vec_size(pending))
	{
		node = VECLAST(pending);
		vec_pop(pending);
		if (node->visit == context->visit) continue;
		node->visit = context->visit;
		if (node->file) vec_add(*files_ref, node->file);
		FOREACH(DependenceNode *, used, node->uses) vec_add(pending, used);
	}
}

static void dep_file_write_path(FILE *file, const char *path)
{
	for (; *path; path++)
	{
		if (*path == ' ' || *path == '#') fputc('\\', file);
		if (*path == '$') fputc('$', file);
		fputc(*path, file);
	}
}

static void dep_file_write_inputs(FILE *file, const char **inputs)
{
	const char *build_dir = compiler.build.build_dir;
	const char *unpack_dir = build_dir ? realpath(file_append_path(build_dir, "unpacked_c3l"), NULL) : NULL;
	const char *current_dir = realpath(".", NULL);
	char full_path[PATH_MAX + 1];
	FOREACH(const char *, input, inputs)
	{
		if (!realpath(input, full_path) || file_path_relative_to(full_path, unpack_dir)) continue;
		const char *relative = file_path_relative_to(full_path, current_dir);
		fputs(" \\\n  ", file);
		dep_file_write_path(file, relative ? relative : full_path);
	}
}

void dep_file_write(DepContext *context, const char *linked, const char **objects, int object_count)
{
	if (!linked && !object_count) error_exit("No output was created, so '%s' cannot be written.", compiler.build.dep_file);
	const char **inputs = compiler.build.input_files;
	if (compiler.build.win.def) vec_add(inputs, compiler.build.win.def);
	FOREACH(const char *, path, compiler.build.object_files) vec_add(inputs, path);
	FOREACH(const char *, path, compiler.build.llvm_ir_files) vec_add(inputs, path);
	FOREACH(const char *, path, compiler.build.csources) vec_add(inputs, path);
	FOREACH(LibraryTarget *, lib, compiler.build.ccompiling_libraries)
	{
		FOREACH(const char *, path, lib->csources) vec_add(inputs, path);
	}

	file_create_folders(compiler.build.dep_file);
	FILE *file = file_open_write(compiler.build.dep_file);
	if (!file) error_exit("Failed to open '%s' for writing.", compiler.build.dep_file);
	int rules = linked ? 1 : object_count;
	for (int i = 0; i < rules; i++)
	{
		const char *output = linked ? linked : objects[i];
		dep_file_write_path(file, output);
		fputc(':', file);
		dep_file_write_inputs(file, inputs);
		const char **files = NULL;
		context->visit++;
		if (compiler.build.single_module != SINGLE_MODULE_ON)
		{
			FOREACH(DependenceObject, object, context->objects)
			{
				if (str_eq(object.name, output)) dep_collect(context, object.node, &files); // NOLINT
			}
		}
		if (!files)
		{
			FOREACH(DependenceObject, object, context->objects) dep_collect(context, object.node, &files); // NOLINT
		}
		dep_file_write_inputs(file, files);
		fputc('\n', file);
	}
	if (fclose(file)) error_exit("Failed to write '%s'.", compiler.build.dep_file);
}
