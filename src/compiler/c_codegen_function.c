#include "c_codegen_internal.h"

// The alignment attribute a variable needs beyond its C type's: sema's alignment for the variable, as LLVM.
const char *c_align_attr_str(Decl *decl, Type *type)
{
	AlignSize align = decl && decl->alignment ? decl->alignment : type_alloca_alignment(type);
	return align > type_abi_alignment(type) ? str_printf("__c3_aligned(%u) ", (unsigned)align) : "";
}

static Type *c_local_static_type(CLocalVar lv)
{
	ASSERT(lv.type && c_safe_type_lower(lv.type)->type_kind != TYPE_VOID);
	return c_safe_type_lower(lv.type);
}

int c_create_label(GenContext *c)
{
	return ++c->id_gen;
}

int c_create_variable(GenContext *c)
{
	return ++c->id_gen;
}

// Names variable `id` `name_`, after its C3 name: the `_` keeps it from hiding a C function or macro of the same
// name. Unique in the function, or in the file for a static, which C declares at file scope. See
// GenContext.var_names.
static void c_name_variable(GenContext *c, VariableId id, const char *name, bool is_static)
{
	if (!name || !char_is_lower_(name[0])) return;
	const char *base   = str_printf("%s_", name);
	const char *unique = c_intern(base);
	for (int n = 2; c_ptr_to_id(htable_get(&c->used_var_names, (void *)unique)) == c->name_scope ||
	                (is_static && htable_get(&c->used_static_names, (void *)unique)); n++)
	{
		unique = c_intern(str_printf("%s_%d", base, n));
	}
	htable_set(&c->used_var_names, (void *)unique, c_id_to_ptr(c->name_scope));
	if (is_static) htable_set(&c->used_static_names, (void *)unique, (void *)1);
	htable_set(&c->var_names, c_id_to_ptr(id), (void *)unique);
}

void c_register_function_local(GenContext *c, VariableId id, Type *type, bool is_static, Decl *decl)
{
	Type *lowered = c_safe_type_lower(type);
	ASSERT(lowered->type_kind != TYPE_VOID);
	CLocalVar lv = {.id = id, .type = lowered, .is_static = is_static, .is_alloca = false, .alloca_count = 0, .decl = decl};
	vec_add(c->function_locals, lv);
}

VariableId c_emit_alloca_array(GenContext *c, Type *base_type, ArrayIndex count)
{
	Type *lowered = c_safe_type_lower(base_type);
	ASSERT(lowered->type_kind != TYPE_VOID);
	c_emit_type_forward_decl(c, lowered);
	VariableId id = c_create_variable(c);
	CLocalVar lv = {.id = id, .type = lowered, .is_static = c->in_startup, .is_alloca = true, .alloca_count = count, .decl = NULL};
	vec_add(c->function_locals, lv);
	return id;
}

VariableId c_emit_temp_var(GenContext *c, CValue *value, Type *type)
{
	Type *lowered = c_safe_type_lower(type);
	ASSERT(lowered->type_kind != TYPE_VOID);
	c_emit_type_forward_decl(c, lowered);
	VariableId id = c_create_variable(c);
	c_register_function_local(c, id, lowered, false, NULL);
	if (value)
	{
		*value = (CValue){.var = id, .type = lowered};
	}
	return id;
}

VariableId c_get_or_create_decl_var(GenContext *c, Decl *decl)
{
	decl    = c_decl_unwrap(decl);
	VariableId v = c_ptr_to_id(htable_get(&c->local_vars, decl));
	if (v)
	{
		return v;
	}

	VariableId var = c_create_variable(c);
	htable_set(&c->local_vars, decl, c_id_to_ptr(var));
	Type *var_type = c_decl_type(decl);
	ASSERT(var_type && var_type->type_kind != TYPE_VOID);
	bool is_static = (decl->decl_kind == DECL_VAR && (decl->var.is_static || decl->var.kind == VARDECL_CONST));
	c_name_variable(c, var, decl->name, is_static);
	c_register_function_local(c, var, var_type, is_static, decl);
	if (decl->decl_kind == DECL_VAR && IS_OPTIONAL(decl))
	{
		c_get_decl_fault_var(c, decl);
	}
	return var;
}

VariableId c_get_decl_fault_var(GenContext *c, Decl *decl)
{
	decl = decl_raw(decl);
	if (decl->decl_kind != DECL_VAR || decl->var.kind == VARDECL_UNWRAPPED || !IS_OPTIONAL(decl))
	{
		return 0;
	}
	VariableId v = c_ptr_to_id(htable_get(&c->local_fault_vars, decl));
	if (v)
	{
		return v;
	}
	VariableId fvar = c_create_variable(c);
	htable_set(&c->local_fault_vars, decl, c_id_to_ptr(fvar));
	bool is_static = (decl->var.is_static || decl->var.kind == VARDECL_CONST);
	if (decl->name) c_name_variable(c, fvar, str_printf("%s_fault", decl->name), is_static);
	c_register_function_local(c, fvar, type_fault, is_static, decl);
	return fvar;
}

// The C lvalue holding the fault of an optional variable, NULL when the variable has none.
const char *c_decl_fault_ref(GenContext *c, Decl *decl)
{
	decl = decl_raw(decl);
	if (decl->decl_kind != DECL_VAR || decl->var.kind == VARDECL_UNWRAPPED || !IS_OPTIONAL(decl)) return NULL;
	if (c_is_file_global(decl))
	{
		c_emit_global_decl(c, decl);
		return c_get_global_fault_name(decl);
	}
	return str_printf("___var_%d", c_get_decl_fault_var(c, decl));
}

// The fault to check when reading the variable `ident` names, NULL when there is none.
// Reading an unwrapped variable (after `try`) checks nothing, while assigning to it writes the original's fault.
const char *c_ident_read_fault_ref(GenContext *c, Decl *ident)
{
	while (ident->replacement) ident = ident->replacement;
	while (ident->decl_kind == DECL_ALIAS) ident = ident->define_decl.alias;
	if (ident->decl_kind == DECL_VAR && ident->var.kind == VARDECL_UNWRAPPED) return NULL;
	return c_decl_fault_ref(c, ident);
}

// Jump to the catch target with the fault `fault`, which is known to be set.
void c_emit_fault_to_optional_exit(GenContext *c, const char *fault)
{
	ASSERT(c->catch.label && "Optional evaluated without a catch target");
	if (c->catch.fault) PRINTF("%s = (c3fault_t)%s;\n", c->catch.fault, fault);
	PRINTF("goto __C3_LABEL_%d;\n", c->catch.label);
}

// Jump to the catch target if the C expression `fault` is set.
void c_emit_jump_to_optional_exit(GenContext *c, const char *fault)
{
	PRINTF("if (__builtin_expect(%s != NULL, 0)) {\n", fault);
	c_emit_fault_to_optional_exit(c, fault);
	PRINT("}\n");
}

// Storing `rhs` into an optional variable whose fault lives in `fault_ref`:
//   c_optional_assign_begin, emit rhs and store the value, c_optional_assign_end.
// A fault in rhs is written to `fault_ref` and skips the store. If the enclosing expression also wants
// the fault it is passed on, otherwise execution continues after the assignment.
void c_optional_assign_begin(GenContext *c, COptionalAssign *assign, const char *fault_ref, Expr *rhs)
{
	*assign = (COptionalAssign){ .saved = c->catch, .fault_ref = fault_ref };
	if (!fault_ref) return;
	if (!IS_OPTIONAL(rhs))
	{
		c->catch = NO_CATCH;
		return;
	}
	assign->after = c_create_label(c);
	if (c->catch.fault) assign->rejump = c_create_label(c);
	c->catch = (CCatch){ assign->rejump ? assign->rejump : assign->after, fault_ref };
}

void c_optional_assign_end(GenContext *c, COptionalAssign *assign)
{
	if (!assign->fault_ref) return;
	PRINTF("%s = NULL;\n", assign->fault_ref);
	c->catch = assign->saved;
	if (!assign->after) return;
	if (assign->rejump)
	{
		PRINTF("goto __C3_LABEL_%d;\n", assign->after);
		c_emit_label(c, assign->rejump);
		c_emit_fault_to_optional_exit(c, assign->fault_ref);
	}
	c_emit_label(c, assign->after);
}

VariableId c_ensure_cvalue_var(GenContext *c, CValue *val, Type *fallback_type)
{
	if (val->var != 0)
	{
		return val->var;
	}

	// A value without a type, of an expression that never returns (`FAULT~!!` as a case), takes the caller's type.
	Type *t = c_safe_type_lower(val->type->type_kind != TYPE_VOID ? val->type : fallback_type);
	ASSERT(t->type_kind != TYPE_VOID);

	val->type = t;
	val->var  = c_create_variable(c);
	c_emit_type_forward_decl(c, t);
	c_emit_var_zero_init(c, val->var, t);
	return val->var;
}

// Reading the value of an optional variable (CValue.fault) jumps to the catch target on a fault.
void c_value_check_fault(GenContext *c, CValue *val)
{
	if (!val->fault) return;
	c_emit_jump_to_optional_exit(c, val->fault);
	val->fault = NULL;
}

// A copy of the value that lives as long as the function, so its address can be used.
VariableId c_value_in_memory(GenContext *c, CValue *val)
{
	Type *t = c_safe_type_lower(val->type);
	c_emit_type_forward_decl(c, t);
	VariableId temp = c_create_variable(c);
	vec_add(c->function_locals, ((CLocalVar){ .id = temp, .type = t, .is_alloca = true }));
	c_emit_assign_var(c, temp, t, val);
	return temp;
}

// A lanewise vector result: declares `result_type ___var_<result_var>` and sets every lane k to `tmpl`, where `$<i>`
// stands for lane k of args[i] (a vector) or args[i] itself (a scalar, shared by all lanes), and `$k` for k.
void c_emit_lanewise(GenContext *c, int result_var, Type *result_type, const char *tmpl, CValue *args, int arg_count)
{
	int len = (int)result_type->array.len;
	ASSERT(c_type_is_vec_or_arr(result_type) && len > 0);
	PRINTF("%s ___var_%d;\n", c_type_name(c, result_type), result_var);
	for (int k = 0; k < len; k++)
	{
		scratch_buffer_push();
		scratch_buffer_clear();
		for (const char *p = tmpl; *p; p++)
		{
			if (p[0] != '$')
			{
				scratch_buffer_append_char(*p);
				continue;
			}
			p++;
			if (*p == 'k')
			{
				scratch_buffer_append_unsigned_int(k);
				continue;
			}
			int i = *p - '0';
			ASSERT(i >= 0 && i < arg_count);
			scratch_buffer_printf("___var_%d", args[i].var);
			if (c_type_is_vec_or_arr(c_safe_type_lower(args[i].type))) scratch_buffer_printf(".ptr[%d]", k);
		}
		const char *lane = scratch_buffer_copy();
		scratch_buffer_pop();
		PRINTF("___var_%d.ptr[%d] = %s;\n", result_var, k, lane);
	}
}

// The lvalue address `addr` as a memcpy argument. Through an integer when it is less aligned than its type, as
// compilers may assume a `T*` is aligned for T.
const char *c_addr_bytes(const CValue *addr)
{
	return str_printf(addr->align ? "(void*)(uintptr_t)___var_%d" : "(void*)___var_%d", addr->var);
}

void c_emit_label(GenContext *c, int label_id)
{
	if (!label_id)
	{
		return;
	}
	PRINTF("__C3_LABEL_%d:;\n", label_id);
	c->current_block_live = true;
}

void c_emit_var_zero_init(GenContext *c, VariableId var_id, Type *type)
{
	const char *tname = c_type_name(c, type);
	PRINTF("%s ___var_%d = %s;\n", tname, var_id, c_type_zero_literal(type));
}

// Store `src` into the C lvalue `dst`. Sema makes every conversion explicit, so the source has the destination's
// type (compared by C name: two Type* for one C type are the same in C).
// A source without a variable is zero.
void c_emit_store(GenContext *c, const char *dst, Type *type, CValue *src)
{
	type = c_safe_type_lower(type);
	if (type->type_kind == TYPE_VOID) return;
	if (!src || src->var == 0)
	{
		if (c_type_is_aggregate(type))
		{
			PRINTF("__c3_memset(&%s, 0, sizeof(%s));\n", dst, c_type_name(c, type));
		}
		else
		{
			PRINTF("%s = (%s)%s;\n", dst, c_type_name(c, type), c_type_zero_literal(type));
		}
		return;
	}
	ASSERT(src->type && strcmp(c_type_name(c, type), c_type_name(c, c_safe_type_lower(src->type))) == 0);
	PRINTF("%s = ___var_%d;\n", dst, src->var);
}

void c_emit_assign_var(GenContext *c, VariableId dst_var, Type *dst_type, CValue *src_val)
{
	c_emit_store(c, str_printf("___var_%d", dst_var), dst_type, src_val);
}

static bool c_type_is_zero_sized(Type *type)
{
	return c_type_is_resolved(type) && type_size(type) == 0;
}

// The return convention, as LLVM's c_abi_func_create.
CRet c_signature_ret(Signature *sig)
{
	Type *rtype = typeget(sig->rtype);
	Type *value = c_safe_type_lower(type_no_optional(rtype));
	if (!value || value->type_kind == TYPE_VOID || c_type_is_zero_sized(value)) value = NULL;
	return (CRet){ .optional = type_is_optional(rtype), .value = value };
}

// Windows passes a parameter aligned to 128 or more as a pointer to a copy, which the callee copies.
// cl rejects it by value (C2719).
bool c_param_by_ref(Type *type)
{
	return compiler.platform.os == OS_TYPE_WIN32 && c_type_is_resolved(type) && type_abi_alignment(type) >= 128;
}

bool c_param_is_split(Type *type)
{
	return c_type_is_resolved(type) && type_flatten(type)->type_kind == TYPE_SLICE;
}

// c == NULL: declares nothing.
const char *c_signature_str(GenContext *c, Signature *sig, const char *declarator, CSigOpts opts)
{
	CRet ret = c_signature_ret(sig);
	if (c && ret.value) c_emit_type_forward_decl(c, ret.value);
	const char *ret_tname = ret.optional ? "c3fault_t" : (ret.value ? c_arg_type_name(c, ret.value) : "void");
	// The value of an optional comes back through a pointer in front of the other parameters.
	const char *params = (ret.optional && ret.value) ? str_printf("%s *%s", c_type_name(c, ret.value), opts.names ? "___ret_out" : "") : "";
	int count          = params[0] ? 1 : 0;
	int arg_index      = 0;
	FOREACH_IDX(i, Decl *, p, sig->params)
	{
		Type *ptype = c_decl_type(p);
		if (c_type_is_zero_sized(ptype)) continue;
		if (c_param_is_split(ptype))
		{
			Type *ptr_type = type_get_ptr(type_flatten(ptype)->array.base);
			if (c) c_emit_type_forward_decl(c, ptr_type);
			params = str_printf("%s%s%s%s, %s%s", params, count++ ? ", " : "", c_type_name(c, ptr_type), opts.names ? str_printf(" %s_ptr", opts.names[i]) : "",
			                    c_type_name(c, type_sz), opts.names ? str_printf(" %s_len", opts.names[i]) : "");
			arg_index++;
			continue;
		}
		if (c) c_emit_type_forward_decl(c, ptype);
		const char *tname = (opts.is_main && (arg_index == 1 || arg_index == 2)) ? "char**" : c_arg_type_name(c, ptype);
		if (c_param_by_ref(ptype)) tname = str_printf("%s*", tname);
		params            = str_printf("%s%s%s%s%s", params, count ? ", " : "", tname, opts.names ? " " : "", opts.names ? opts.names[i] : "");
		count++;
		arg_index++;
	}
	if (sig->variadic == VARIADIC_RAW)
	{
		params = count ? str_printf("%s, ...", params) : "__C3_VARIADIC_ONLY";
	}
	else if (!count)
	{
		params = "void";
	}
	return str_printf("%s %s(%s)", ret_tname, declarator, params);
}

bool c_fn_is_main(Decl *fn)
{
	return strcmp(c_get_decl_name(fn), "main") == 0 && vec_size(fn->func_decl.signature.params) <= 3;
}

static bool c_emit_function_decl_here(GenContext *c, Decl *fn);

bool c_emit_function_decl(GenContext *c, Decl *fn)
{
	ByteBuffer *prev = c_decl_stream_enter(c, c->decl_buffer);
	bool emitted     = c_emit_function_decl_here(c, fn);
	c->buffer        = prev;
	return emitted;
}

// gcc has no name for the missing ones.
static const char *c_gcc_aarch64_feature_name[AARCH64_FEATURE_LAST + 1] = {
	[AARCH64_FEAT_CRC] = "crc",
	[AARCH64_FEAT_LSE] = "lse",
	[AARCH64_FEAT_RDM] = "rdma",
	[AARCH64_FEAT_FP_ARMV8] = "fp",
	[AARCH64_FEAT_NEON] = "simd",
	[AARCH64_FEAT_AES] = "aes",
	[AARCH64_FEAT_ALTNZCV] = "flagm2",
	[AARCH64_FEAT_BF16] = "bf16",
	[AARCH64_FEAT_COMPLXNUM] = "fcma",
	[AARCH64_FEAT_DOTPROD] = "dotprod",
	[AARCH64_FEAT_FLAGM] = "flagm",
	[AARCH64_FEAT_FP16FML] = "fp16fml",
	[AARCH64_FEAT_FPTOINT] = "frintts",
	[AARCH64_FEAT_FULLFP16] = "fp16",
	[AARCH64_FEAT_I8MM] = "i8mm",
	[AARCH64_FEAT_JSCONV] = "jscvt",
	[AARCH64_FEAT_PAUTH] = "pauth",
	[AARCH64_FEAT_PREDRES] = "predres",
	[AARCH64_FEAT_RCPC] = "rcpc",
	[AARCH64_FEAT_SB] = "sb",
	[AARCH64_FEAT_SHA2] = "sha2",
	[AARCH64_FEAT_SHA3] = "sha3",
	[AARCH64_FEAT_SME] = "sme",
	[AARCH64_FEAT_SME2] = "sme2",
	[AARCH64_FEAT_SME_F64F64] = "sme-f64f64",
	[AARCH64_FEAT_SME_I16I64] = "sme-i16i64",
	[AARCH64_FEAT_SSBS] = "ssbs",
	[AARCH64_FEAT_WFXT] = "wfxt",
};

// The names gcc has for the target's CPU features. On ARM it only selects a whole architecture or FPU.
static const char **c_gcc_feature_names(void)
{
	if (asm_target_is_x86() || asm_target_is_riscv()) return compiler.platform.cpu_feature_names;
	return asm_target_is_aarch64() ? c_gcc_aarch64_feature_name : NULL;
}

// The argument of the GNU target attribute, empty if it can't enable any of the features.
static const char *c_cpu_feature_list(CpuFeatures *features, const char **names)
{
	// Not accepted by gcc or clang, they are only left out of the generated C.
	static const bool x86_skip[X86_FEATURE_LAST + 1] = {
		[X86_FEAT_AMX_TF32] = true,
		[X86_FEAT_AMX_TRANSPOSE] = true,
		[X86_FEAT_AVX10_1] = true,
		[X86_FEAT_AVX10_1_256] = true,
		[X86_FEAT_AVX10_1_512] = true,
		[X86_FEAT_AVX10_2] = true,
		[X86_FEAT_AVX10_2_256] = true,
		[X86_FEAT_AVX10_2_512] = true,
		[X86_FEAT_AVX5124FMAPS] = true,
		[X86_FEAT_AVX5124VNNIW] = true,
		[X86_FEAT_AVX512BMM] = true,
		[X86_FEAT_AVX512ER] = true,
		[X86_FEAT_AVX512PF] = true,
		[X86_FEAT_APX_CCMP] = true,
		[X86_FEAT_APX_CF] = true,
		[X86_FEAT_CMOV] = true,
		[X86_FEAT_CMPXCHG8B] = true,
		[X86_FEAT_APX_EGPR] = true,
		[X86_FEAT_EVEX512] = true,
		[X86_FEAT_INVPCID] = true,
		[X86_FEAT_JMPABS] = true,
		[X86_FEAT_APX_NDD] = true,
		[X86_FEAT_APX_NF] = true,
		[X86_FEAT_APX_PPX] = true,
		[X86_FEAT_PREFETCHWT1] = true,
		[X86_FEAT_APX_PUSH2POP2] = true,
		[X86_FEAT_RDPRU] = true,
		[X86_FEAT_VZEROUPPER] = true,
		[X86_FEAT_X87] = true,
		[X86_FEAT_APX_ZU] = true,
	};
	if (!names) return "";
	bool is_x86 = asm_target_is_x86();
	bool is_riscv = asm_target_is_riscv();
	bool has_plus = is_riscv || names == c_gcc_aarch64_feature_name;
	scratch_buffer_clear();
	for (int i = 0; i < compiler.platform.cpu_feature_count; i++)
	{
		if (!names[i] || !target_cpu_features_has(features, i)) continue;
		if ((is_x86 && x86_skip[i]) || (is_riscv && i == RISCV_FEAT_RELAX)) continue;
		if (scratch_buffer_len()) scratch_buffer_append_char(',');
		else if (is_riscv) scratch_buffer_append("arch=");
		if (has_plus) scratch_buffer_append_char('+');
		scratch_buffer_append(names[i]);
	}
	return scratch_buffer_copy();
}

static const char *c_cpu_attrs(CpuFeatures *features)
{
	const char **gcc_names = c_gcc_feature_names();
	const char **clang_names = compiler.platform.cpu_feature_names;
	const char *clang_list = c_cpu_feature_list(features, clang_names);
	if (gcc_names == clang_names) return clang_list[0] ? str_printf("__C3_CPU(\"%s\") ", clang_list) : "";
	const char *gcc_list = c_cpu_feature_list(features, gcc_names);
	const char *attrs = gcc_list[0] ? str_printf("__C3_CPU_GCC(\"%s\") ", gcc_list) : "";
	return clang_list[0] ? str_printf("%s__C3_CPU_CLANG(\"%s\") ", attrs, clang_list) : attrs;
}

// Whether the C compiler can't enable any of `features` for a single function, and the program doesn't have them either.
bool c_compiler_ignores_cpu_features(CpuFeatures *features)
{
	if (!target_cpu_features_missing(features, NULL)) return false;
	const char *cc = find_c_compiler();
	bool is_clang = cc_is_clang(cc);
	if (cc_is_tcc(cc) || (cc_is_msvc(cc) && !is_clang)) return true;
	// A plain `cc` may be clang, which knows all that gcc does.
	bool is_gcc = !is_clang && strstr(cc, "gcc");
	return !c_cpu_feature_list(features, is_gcc ? c_gcc_feature_names() : compiler.platform.cpu_feature_names)[0];
}

// The attributes of function `fn` (c_runtime.h). gcc drops a constructor's priority unless every declaration has it;
// __C3_INLINE is only on the definition, as an always-inline call to a body in another file fails to compile.
static const char *c_function_attrs(Decl *fn, bool is_definition)
{
	const char *attrs = "";
	if (fn->func_decl.attr_init || fn->func_decl.attr_finalizer)
	{
		// GNU reserves priorities up to 100, and 101 runs the global initializers. The highest ones share a priority.
		uint32_t prio = fn->func_decl.priority ? fn->func_decl.priority : MAX_PRIORITY;
		int c_prio    = prio == MAX_PRIORITY ? MAX_PRIORITY : MIN((int)prio + 101, MAX_PRIORITY - 1);
		attrs         = str_printf("__C3_%s(%d) ", fn->func_decl.attr_init ? "INIT" : "FINI", c_prio);
	}
	CpuFeatures *cpu_features = decl_get_cpu_features(fn);
	if (fn->func_decl.attr_inline && is_definition && !cpu_features) attrs = str_printf("%s__C3_INLINE ", attrs);
	if (fn->func_decl.attr_noinline) attrs = str_printf("%s__C3_NOINLINE ", attrs);
	if (fn->func_decl.signature.attrs.noreturn) attrs = str_printf("%s__C3_NORETURN ", attrs);
	if (fn->func_decl.attr_naked) attrs = str_printf("%s__C3_NAKED ", attrs);
	if (cpu_features) attrs = str_printf("%s%s", attrs, c_cpu_attrs(cpu_features));
	switch (fn->func_decl.interrupt)
	{
		case INTERRUPT_NONE:
			break;
		case INTERRUPT_DEFAULT:
			attrs = str_printf("%s__C3_INTERRUPT(%s) ", attrs, compiler.platform.arch == ARCH_TYPE_AVR ? "signal" : "interrupt");
			break;
		case INTERRUPT_SUPERVISOR:
			attrs = str_printf("%s__C3_INTERRUPT(interrupt(\"supervisor\")) ", attrs);
			break;
		case INTERRUPT_NESTED:
			attrs = str_printf("%s__C3_INTERRUPT(interrupt) ", attrs);
			break;
	}
	if (fn->attrs_resolved && fn->attrs_resolved->section)
	{
		attrs = str_printf("%s__C3_SECTION_FN(\"%s\") ", attrs, fn->attrs_resolved->section);
	}
	return attrs;
}

static bool c_emit_function_decl_here(GenContext *c, Decl *fn)
{
	if (!fn || fn->replacement || fn->decl_kind != DECL_FUNC || fn->is_template || fn->func_decl.attr_interface_method)
	{
		return false;
	}
	const char *fn_name = c_get_decl_name(fn);

	if (htable_get(&c->decl_names, (void *)fn_name))
	{
		return false;
	}
	CSigOpts opts         = { .is_main = c_fn_is_main(fn) };
	const char *signature = c_signature_str(c, &fn->func_decl.signature, fn_name, opts);
	// The prototype is kept: calls through an extern declaration with another signature cast to their own.
	htable_set(&c->decl_names, (void *)fn_name, (void *)signature);
	// `(name)` keeps a function-like macro of the runtime header (MSVC's `_setjmp`) from expanding.
	if (fn->is_extern) signature = c_signature_str(c, &fn->func_decl.signature, str_printf("(%s)", fn_name), opts);
	PRINTF("%s%s%s %s", c_function_attrs(fn, false), c_decl_export_attrs(fn, false), c_fn_is_internal(fn) ? "static" : (decl_may_be_missing(fn) ? "extern __c3_weak_extern" : "extern"), signature);
	if (c_decl_needs_asm_label(fn))
	{
		PRINTF(" __asm__(\"%s\")", c_get_decl_asm_name(fn));
	}
	if (!c_fn_is_internal(fn)) PRINT(c_internal_symbol_label(fn));
	const char *ext_symbol = c_decl_ext_symbol(fn);
	if (ext_symbol)
	{
		PRINTF(" %s", ext_symbol);
		// A local of the same name would hide it where it is the plain symbol (cl.exe), see c_write_named_line.
		htable_set(&c->decl_names, (void *)c_intern(c_sanitize_name(c_get_decl_asm_name(fn))), (void *)1);
	}
	PRINT(";\n");
	return !fn->is_extern;
}

static void c_emit_local_var_declaration(GenContext *c, CLocalVar *lv)
{
	htable_set(&c->declared_vars, c_id_to_ptr(lv->id), (void *)1);
	ASSERT(lv->type);
	Type *vt = c_safe_type_lower(lv->type);
	ASSERT(vt->type_kind != TYPE_VOID);
	c_emit_type_forward_decl(c, vt);
	const char *tname     = c_type_name(c, vt);
	const char *align_str = c_align_attr_str(lv->decl, vt);
	if (lv->alloca_count > 0)
	{
		PRINTF("\t%s%s%s ___var_%d[%lld] = {0};\n", lv->is_static ? "static " : "", align_str, tname, lv->id, (long long)lv->alloca_count);
		return;
	}
	PRINTF("\t%s%s ___var_%d = %s;\n", align_str, tname, lv->id, c_type_zero_literal(vt));
}

// The locals not declared in place (c_declare_local_here), at the top of the function.
void c_emit_local_var_declarations(GenContext *c)
{
	FOREACH_REF(CLocalVar, lv, c->function_locals)
	{
		if (!lv->decl && !lv->is_alloca) continue;
		if (htable_get(&c->declared_vars, c_id_to_ptr(lv->id))) continue;
		c_emit_local_var_declaration(c, lv);
	}
}

// Declares local `id` where C3 does, so debuggers show it in its scope only, as LLVM's lexical blocks.
void c_declare_local_here(GenContext *c, VariableId id)
{
	if (!id || htable_get(&c->declared_vars, c_id_to_ptr(id))) return;
	FOREACH_REF(CLocalVar, lv, c->function_locals)
	{
		if (lv->id == id && !lv->is_static)
		{
			c_emit_local_var_declaration(c, lv);
			return;
		}
	}
}

void c_emit_function(GenContext *c, Decl *fn)
{
	if (!fn || fn->decl_kind != DECL_FUNC || fn->is_extern || !fn->func_decl.body || fn->func_decl.attr_interface_method)
	{
		return;
	}
	c->name_scope++;

	Signature *sig      = &fn->func_decl.signature;
	const char *fn_name = c_get_decl_name(fn);

	c->cur_ret                  = c_signature_ret(sig);
	c->cur_func_name            = fn->name;
	c->cur_func_decl            = fn;
	c->catch                    = NO_CATCH;
	c->defer_error_var          = NULL;
	c->current_block_live       = true;
	c->retval                   = (CValue){0};
	c->function_locals          = NULL;

	memset(c->local_vars.entries, 0, (c->local_vars.mask + 1) * sizeof(HTEntry *));
	memset(c->local_fault_vars.entries, 0, (c->local_fault_vars.mask + 1) * sizeof(HTEntry *));
	memset(c->declared_vars.entries, 0, (c->declared_vars.mask + 1) * sizeof(HTEntry *));

	if (fn->func_decl.attr_naked)
	{
		// A naked function may only hold asm statements: no parameter copies, locals, blocks or return. Sema allows
		// nothing else that emits code.
		const char **names = NULL;
		for (int i = 0; i < (int)vec_size(sig->params); i++) vec_add(names, str_printf("___var_%d", c_create_variable(c)));
		const char *no_params[1] = { NULL };
		const char *signature    = c_signature_str(c, sig, fn_name, (CSigOpts){ .names = names ? names : no_params });
		bool is_weak             = fn->is_weak || decl_should_weaken(fn);
		c_emit_line(c, fn->loc);
		PRINTF("%s%s%s%s {\n", c_function_attrs(fn, true), c_decl_export_attrs(fn, true),
		       c_fn_is_internal(fn) ? "static " : (is_weak ? "__c3_weak_fn " : ""), signature);
		Ast *body = astptrzero(fn->func_decl.body);
		for (AstId current = body ? body->compound_stmt.first_stmt : 0; current;)
		{
			Ast *stmt = ast_next(&current);
			if (stmt->ast_kind == AST_ASM_BLOCK_STMT || stmt->ast_kind == AST_CT_COMPOUND_STMT) c_emit_stmt(c, stmt);
		}
		PRINT("}\n");
		if (compiler.build.debug_info != DEBUG_INFO_NONE) PRINT(C_LINE_RESET);
		PRINT("\n");
		return;
	}

	ByteBuffer body_buf;
	byte_buffer_init(&body_buf, 0);
	ByteBuffer *prev_buf = c->buffer;
	c->buffer            = &body_buf;

	// A split slice parameter arrives as ___var_N_ptr and ___var_N_len of an unnamed variable N. Suffixing the named
	// variable instead could spell a global, as `foo_` + `_len` is the mangled `foo::len`.
	VariableId *split_ids = NULL;
	FOREACH(Decl *, d, sig->params)
	{
		Type *ptype = c_decl_type(d);
		c_emit_type_forward_decl(c, ptype);
		VariableId vid = c_create_variable(c);
		vec_add(split_ids, c_param_is_split(ptype) ? c_create_variable(c) : 0);
		d = c_decl_unwrap(d);
		htable_set(&c->local_vars, d, c_id_to_ptr(vid));
		c_name_variable(c, vid, d->name, false);
		if (c_param_is_split(ptype))
		{
			c_register_function_local(c, vid, ptype, false, d);
			VariableId split = split_ids[vec_size(split_ids) - 1];
			PRINTF("___var_%d.ptr = ___var_%d_ptr;\n___var_%d.len = ___var_%d_len;\n", vid, split, vid, split);
		}
		else if (c_param_by_ref(ptype))
		{
			c_register_function_local(c, vid, ptype, false, d);
			PRINTF("__c3_memcpy(&___var_%d, ___ref_%d, sizeof(%s));\n", vid, vid, c_type_name(c, ptype));
		}
		else if (c_type_is_half(ptype))
		{
			c_register_function_local(c, vid, ptype, false, d);
			PRINTF("___var_%d = %s;\n", vid, c_from_arg_str(ptype, str_printf("___arg_%d", vid)));
		}
		else
		{
			htable_set(&c->declared_vars, c_id_to_ptr(vid), (void *)1);
		}
		if (d->var.not_null && safe_mode_enabled() && type_is_pointer(ptype))
		{
			c_emit_panic_if(c, str_printf("___var_%d == NULL", vid), PANIC_FN_REF_PARAM, d->loc, d->name ? d->name : "(anon)", NULL, NULL);
		}
	}

	c_emit_stmt(c, astptrzero(fn->func_decl.body));

	if (c->current_block_live)
	{
		if (c->cur_ret.optional)
		{
			PRINT("return NULL;\n");
		}
		else if (c->cur_ret.value)
		{
			const char *zero = str_printf("(%s)%s", c_type_name(c, c->cur_ret.value), c_type_zero_literal(c->cur_ret.value));
			PRINTF("return %s;\n", c_to_arg_str(c->cur_ret.value, zero));
		}
		else
		{
			PRINT("return;\n");
		}
	}

	c->buffer = prev_buf;

	// Initializers may take the address of a static the body never used, which registers it, so they are rendered before
	// anything is printed, and the statics are tentatively defined before any initializer.
	const char **static_inits   = NULL;
	CStartupInit *startup_inits = NULL;
	ByteBuffer init_buf;
	byte_buffer_init(&init_buf, 0);
	c->buffer = &init_buf;
	for (int i = 0; i < (int)vec_size(c->function_locals); i++)
	{
		CLocalVar lv = c->function_locals[i];
		vec_add(static_inits, "{0}");
		if (!lv.is_static || htable_get(&c->declared_vars, c_id_to_ptr(lv.id))) continue;
		// The fault slot of an optional static starts empty (no fault); the initializer is the value's.
		bool is_fault_slot = lv.decl && c_ptr_to_id(htable_get(&c->local_fault_vars, decl_raw(lv.decl))) == lv.id;
		Expr *init         = lv.decl && !is_fault_slot ? lv.decl->var.init_expr : NULL;
		if (!init) continue;
		if (!c_can_emit_static_initializer(init))
		{
			vec_add(startup_inits, c_startup_init(c, lv.decl));
			continue;
		}
		init_buf.write_idx = 0;
		c_emit_const_init_expr(c, init, c_local_static_type(lv));
		static_inits[i] = str_copy((const char *)init_buf.bytes.ptr, init_buf.write_idx);
	}
	const char *startup = NULL;
	if (startup_inits)
	{
		init_buf.write_idx       = 0;
		const char *startup_name = str_printf("__c3_init_statics_%s", fn_name);
		c_emit_statics_startup_function(c, startup_name, startup_inits);
		startup = str_copy((const char *)init_buf.bytes.ptr, init_buf.write_idx);
	}
	byte_buffer_free(&init_buf);
	c->buffer = prev_buf;
	for (int pass = 0; pass < 2; pass++)
	{
		FOREACH_IDX(i, CLocalVar, lv, c->function_locals)
		{
			if (!lv.is_static || htable_get(&c->declared_vars, c_id_to_ptr(lv.id))) continue;
			bool is_tls = lv.decl && lv.decl->var.is_threadlocal;
			// C has no tentative definition of a thread local.
			if (pass == 0 && is_tls) continue;
			Type *vt = c_local_static_type(lv);
			c_emit_type_forward_decl(c, vt);
			PRINTF("static %s%s%s ___var_%d", c_align_attr_str(lv.decl, vt), is_tls ? "__c3_thread_local " : "",
			       c_type_name(c, vt), lv.id);
			if (pass == 0)
			{
				PRINT(";\n");
				continue;
			}
			htable_set(&c->declared_vars, c_id_to_ptr(lv.id), (void *)1);
			PRINTF(" = %s;\n", i < (int)vec_size(static_inits) ? static_inits[i] : "{0}");
		}
	}
	if (startup) PRINT(startup);

	bool is_structor = fn->func_decl.attr_init || fn->func_decl.attr_finalizer;
	uint32_t prio    = fn->func_decl.priority ? fn->func_decl.priority : MAX_PRIORITY;

	bool is_weak       = fn->is_weak || decl_should_weaken(fn);
	const char **names = NULL;
	FOREACH_IDX(i, Decl *, d, sig->params)
	{
		Decl *rd       = d ? c_decl_unwrap(d) : NULL;
		VariableId vid = split_ids[i] ? split_ids[i] : c_ptr_to_id(htable_get(&c->local_vars, rd));
		Type *ptype    = c_decl_type(d);
		vec_add(names, str_printf(c_param_by_ref(ptype) ? "___ref_%d" : c_type_is_half(ptype) ? "___arg_%d" : "___var_%d", vid));
	}
	// A NULL list means unnamed parameters, but ___ret_out still needs its name without parameters.
	const char *no_params[1] = { NULL };
	const char *signature    = c_signature_str(c, sig, fn_name, (CSigOpts){ .names = names ? names : no_params, .is_main = c_fn_is_main(fn) });
	c_emit_line(c, fn->loc);
	PRINTF("%s%s%s%s {\n", c_function_attrs(fn, true), c_decl_export_attrs(fn, true), c_fn_is_internal(fn) ? "static " : (is_weak ? "__c3_weak_fn " : ""), signature);

	c_emit_local_var_declarations(c);

	if (body_buf.write_idx > 0)
	{
		c_write_bytes(c, body_buf.bytes.ptr, body_buf.write_idx);
	}
	byte_buffer_free(&body_buf);
	PRINT("}\n");
	if (compiler.build.debug_info != DEBUG_INFO_NONE) PRINT(C_LINE_RESET);
	if (is_structor)
	{
		// LLVM's sections for Windows, see __C3_INIT_ENTRY.
		const char *section = prio == MAX_PRIORITY ? "XCU" : prio == 400 ? "XCL"
		                    : str_printf("XC%c%05u", prio < 200 ? 'A' : prio < 400 ? 'C' : 'T', prio);
		PRINTF("__C3_%s_ENTRY(%s, \".CRT$%s\")\n", fn->func_decl.attr_init ? "INIT" : "FINI", fn_name, section);
	}
	PRINT("\n");
}