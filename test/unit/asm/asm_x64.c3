module test::inline_asm::x64 @feat(X86_64);

int global = 10;
tlocal int thread_local = 20;

alias AddMul = fn long(long a, long b);

fn long add_mul(long a, long b) @noinline => a * 10 + b;

fn void rewrite_variable() @test
{
	int x;
	int y;
	asm
	{
		movl x, 4;
		movl y, 5;
		movl y, 6;
	}
	assert(x == 4 && y == 6);
}

fn void instruction_slots() @test
{
	int d = 10;
	asm { decl d; }
	assert(d == 9);
	int value = 5;
	asm
	{
		movl $eax, 5;
		movl $ecx, 8;
		cmpxchgl value, $ecx;
	}
	assert(value == 8);
}

fn void read_modify_write() @test
{
	int a = 1;
	int b = 2;
	int c;
	asm
	{
		movl [&a], 7;
		incl [&b];
		movl c, [&b];
	}
	assert(a == 7 && b == 3 && c == 3);
	int e = 1;
	asm
	{
		cmpl a, 7;
		cmovbl e, b;
	}
	assert(e == 1);
}

fn void negative_immediate() @test
{
	long m = 5;
	asm { addq m, -7; }
	assert(m == -2);
	asm { movq m, -3; }
	assert(m == -3);
}

fn void globals() @test
{
	int x = 5;
	asm
	{
		addl global, x;
		movl $eax, x;
	}
	asm
	{
		addl [&x64::global], 1;
		movl x, [&global];
		addl [&thread_local], x;
	}
	assert(x == 16 && global == 16 && thread_local == 36);
}

// The checks on '*ptr' are emitted in the middle of the asm.
fn void checked_expression() @test
{
	long v = 42;
	long* ptr = &v;
	long res;
	asm
	{
		movq $rax, (*ptr);
		movq res, $rax;
	}
	assert(res == 42);
}

fn void addresses() @test
{
	int[8] buffer = { 1, 2, 3, 4, 5, 6, 7, 8 };
	int* p = &buffer[2];
	long index = 3;
	int a;
	int b;
	int c;
	int d;
	asm
	{
		movl a, [&buffer + 0];
		movl b, [&buffer + index * 4 + 4];
		movl c, [p - 4];
		movl d, [p + index << 2];
	}
	assert(a == 1 && b == 5 && c == 2 && d == 6);
	asm
	{
		movq $rcx, 2;
		leaq $rax, [&buffer];
		addl [$rax + $rcx * 4], 100;
	}
	assert(buffer[2] == 103);
}

fn void shifts() @test
{
	ulong x = 3;
	uint y = 0x80000001;
	asm
	{
		shl x, 32;
		movb $cl, 4;
		shr y, $cl;
	}
	assert(x == 3ul << 32);
	assert(y == 0x08000000);
	asm { shlq [&x], 1; }
	assert(x == 3ul << 33);
}

fn char high_byte_sum(char a, char b, char* p, long index) @noinline
{
	char high;
	char low;
	int extended;
	asm
	{
		movb $al, a;
		movb $ah, b;
		addb $ah, [p + index];
		movb high, $ah;
		movb low, $al;
		movzbl extended, $ah;
	}
	assert(extended == high);
	return high * 10 + low;
}

fn void high_byte() @test
{
	char[2] values = { 1, 4 };
	assert(high_byte_sum(3, 5, &values, 1) == 93);
}

fn void call_function() @test
{
	long res;
	long keep = 5;
	asm @align
	{
		movq $rdi, 4;
		movq $rsi, 2;
		movq $rcx, 4;
		movq $rdx, 2;
		subq $rsp, 32;
		call &add_mul;
		addq $rsp, 32;
		movq res, $rax;
	}
	assert(res == 42 && keep == 5);
	AddMul func = &add_mul;
	asm @align
	{
		movq $rdi, 5;
		movq $rsi, 2;
		movq $rcx, 5;
		movq $rdx, 2;
		movq $rax, &add_mul;
		subq $rsp, 32;
		call $rax;
		addq $rsp, 32;
		movq res, $rax;
	}
	assert(res == 52);
	asm @align
	{
		movq $rdi, 6;
		movq $rsi, 2;
		movq $rcx, 6;
		movq $rdx, 2;
		subq $rsp, 32;
		call func;
		addq $rsp, 32;
		movq res, $rax;
	}
	assert(res == 62);
}

fn long overwrite_arguments(long a, long b) @noinline
{
	long c;
	asm
	{
		movq $rdi, 100;
		movq $rsi, 200;
		movq c, $rdi;
		addq c, $rsi;
	}
	return a + b * 10 + c * 100;
}

fn void clobbered_registers() @test
{
	assert(overwrite_arguments(1, 2) == 30021);
}

module test::inline_asm::x64_memory @feat(X86_64);
import test::inline_asm::other_module;

long long_global = 100;

fn long add_five(long a, long b) @noinline => a + b + 5;

fn long load_before_store(long* p, bool use_value) @noinline
{
	long value = *p;
	asm @pure { movq [p], 9; }
	if (use_value) return add_five(1, value) * 2;
	return 0;
}

fn void store_through_pointer() @test
{
	long x = 1;
	assert(load_before_store(&x, true) == 14 && x == 9);
}

fn void save_stack_pointer() @naked
{
	asm
	{
		movq $rax, $rsp;
		ret;
	}
}

fn long leaf_call(long x) @noinline
{
	long y = x;
	long stack;
	asm @align
	{
		call &save_stack_pointer;
		movq stack, $rax;
		incq [&y];
	}
	return ((stack + 8) & 15) + y;
}

fn void aligned_call() @test
{
	assert(leaf_call(4) == 5);
}

fn void change_saved_registers() @naked @noinline @local
{
	asm { movq $rbx, 77; movq $r12, 77; ret; }
}

fn long call_with_clobber(long a) @noinline @local
{
	long b = a * 3;
	long c = a * 5;
	asm @align @clobber($rbx, $r12) { call &change_saved_registers; }
	return b * 100 + c;
}

fn long string_with_clobber(long* p) @noinline @local
{
	long a = @volatile_load(*p);
	asm("movq $$77, %rax; movq $$77, %rcx; movq $$77, %rdi") @clobber($rax, $rcx, $rdi);
	return a * 3;
}

fn void clobber_registers() @test
{
	assert(call_with_clobber(2) == 610);
	long a = 5;
	assert(string_with_clobber(&a) == 15);
}

// Follows the System V ABI on all targets.
fn long naked_add() @naked
{
	asm
	{
		movq $rcx, 0;
		movq $rax, $rdi;
		addq $rax, $rsi;
		addq $rax, $rdx;
		addq $rax, 100;
		ret;
	}
}

fn void naked_function() @test
{
	long result;
	asm @align
	{
		movq $rdi, 1;
		movq $rsi, 2;
		movq $rdx, 3;
		call &naked_add;
		movq result, $rax;
	}
	assert(result == 106);
}

fn void partial_write() @test
{
	int a = 0x11223344;
	asm { movb [&a], 0x55; }
	assert(a == 0x11223355);
	int b = 42;
	asm
	{
		cmpl b, 0;
		jne DONE;
		movl [&a], 7;
	DONE:
	}
	assert(a == 0x11223355);
}

fn void many_addresses() @test
{
	int[20] buffer;
	asm
	{
		movl [&buffer + 0], 1;
		movl [&buffer + 4], 2;
		movl [&buffer + 8], 3;
		movl [&buffer + 12], 4;
		movl [&buffer + 16], 5;
		movl [&buffer + 20], 6;
		movl [&buffer + 24], 7;
		movl [&buffer + 28], 8;
		movl [&buffer + 32], 9;
		movl [&buffer + 36], 10;
		movl [&buffer + 40], 11;
		movl [&buffer + 44], 12;
		movl [&buffer + 48], 13;
		movl [&buffer + 52], 14;
		movl [&buffer + 56], 15;
		movl [&buffer + 60], 16;
		movl [&buffer + 64], 17;
		movl [&buffer + 68], 18;
		movl [&buffer + 72], 19;
		movl [&buffer + 76], 20;
	}
	int sum;
	foreach (x : buffer) sum += x;
	assert(sum == 210);
}

fn void evaluation_order() @test
{
	int x = 1;
	int a;
	int b;
	asm
	{
		movl a, x;
		movl b, (x++);
	}
	assert(a == 1 && b == 1);
}

fn int increase_parameter(int x) @noinline
{
	asm { addl [&x + 0], 1; }
	return x;
}

fn int write_parameter(int x) @noinline
{
	int* p;
	asm { movq p, &x; }
	*p = 9;
	return x;
}

fn void parameter_address() @test
{
	assert(increase_parameter(5) == 6);
	assert(write_parameter(5) == 9);
}

fn void partial_addresses() @test
{
	int[4] arr = { 1, 2, 3, 4 };
	asm
	{
		movl [&arr], 10;
		movl [&arr + 4], 11;
		movq $rax, &arr;
		movl [$rax + 8], 12;
	}
	assert(arr == (int[4]) { 10, 11, 12, 4 });
}

fn void sign_extended_immediates() @test
{
	long x = 5;
	long y = 5;
	asm
	{
		xorq x, 0xFFFFFFFFFFFFFFFF;
		orq y, 0xFFFFFFFFFFFFFFF0;
	}
	assert(x == -6 && y == -11);
}

alias VoidFn @local = fn void();
int call_count @local;

fn void count_call() @local
{
	call_count++;
}

fn void indirect_call() @test
{
	call_count = 0;
	VoidFn f = &count_call;
	VoidFn[2] fns = { &count_call, &count_call };
	asm @align
	{
		subq $rsp, 128;
		call (f);
		call (fns[1]);
		call &count_call;
		addq $rsp, 128;
	}
	assert(call_count == 3);
}

fn long digits(long a, long b, long c, long d) @noinline @local => a * 1000 + b * 100 + c * 10 + d;

fn long jump_function(long a, long b, long c, long d) @naked @local
{
	asm { jmp &digits; }
}

fn void naked_keeps_arguments() @test
{
	assert(jump_function(1, 2, 3, 4) == 1234);
}

fn void write_unwrapped() @test
{
	int? value = 1;
	if (catch value) unreachable();
	asm { movl value, 3; }
	assert(value == 3);
	asm { movl other_module::thread_value, 4; movl other_module::value, 5; }
	assert(other_module::thread_value == 4 && other_module::value == 5);
}

fn void copied_value() @test
{
	int x = 1;
	int y;
	asm
	{
		decl x;
		movl y, (x);
	}
	assert(x == 0 && y == 1);
}

fn void pure_offset() @test
{
	int[2] x;
	asm @pure
	{
		movl [&x], 3;
		movl [&x + 4], 5;
	}
	assert(x == (int[2]) { 3, 5 });
}

fn void read_by_value_and_address() @test
{
	int x = 3;
	int y;
	asm
	{
		movl $eax, x;
		addl $eax, [&x];
		addl $eax, [&x + 0];
		movl y, $eax;
	}
	assert(y == 9);
}

fn int naked_compile_time() @naked @noinline
{
	asm { movl $eax, 1; }
	$for var $i = 2; $i < 4; $i++:
		asm { addl $eax, ($i); }
	$endfor
	asm { ret; }
}

fn void naked_with_compile_time_loop() @test
{
	assert(naked_compile_time() == 6);
}

fn long push_and_change(long a) @noinline
{
	long b = a + 1;
	long c = a + 2;
	asm @align
	{
		pushq 99;
		pushq 99;
		addq [&c], 10;
		popq $rax;
		popq $rax;
	}
	return b * 100 + c;
}

fn long move_stack_pointer(long a) @noinline
{
	long b = a + 1;
	long c = a + 2;
	asm @align
	{
		subq $rsp, 16;
		movq [$rsp], 99;
		movq [$rsp + 8], 99;
		addq $rsp, 16;
	}
	return b * 100 + c;
}

fn long push_in_string(long a) @noinline
{
	long b = a + 1;
	long c = a + 2;
	asm("pushq $$99; pushq $$99; popq %rax; popq %rax") @align;
	return b * 100 + c;
}

fn void stack_keeps_locals() @test
{
	assert(push_and_change(1) == 213);
	assert(move_stack_pointer(1) == 203);
	assert(push_in_string(1) == 203);
}

module test::inline_asm::x64_labels @feat(X86_64);

fn void loops() @test
{
	long n = 10;
	long sum = 0;
	asm
	{
		movq $rcx, n;
	LOOP:
		addq sum, $rcx;
		decq $rcx;
		jnz LOOP;
	}
	assert(sum == 55 && n == 10);
	sum = 0;
	asm
	{
		movq $rcx, 4;
	AGAIN:
		addq sum, 3;
		loop AGAIN;
	}
	assert(sum == 12);
}

fn int max_asm(int a, int b) @noinline
{
	int res = a;
	asm
	{
		cmpl b, a;
		jle DONE;
		movl res, b;
	DONE:
	}
	return res;
}

fn void skipped_write() @test
{
	assert(max_asm(1, 2) == 2);
	assert(max_asm(5, 2) == 5);
	assert(max_asm(-5, -7) == -5);
}

macro int count_bits(uint value)
{
	int count = 0;
	uint v = value;
	asm
	{
	NEXT:
		testl v, v;
		je DONE;
		movl $eax, v;
		decl $eax;
		notl $eax;
		notl v;
		orl v, $eax;
		notl v;
		incl count;
		jmp NEXT;
	DONE:
	}
	return count;
}

// The same label several times in a function
fn void labels_in_macros() @test
{
	assert(count_bits(0) + count_bits(1) == 1);
	assert(count_bits(0xF0F0) == 8);
	for (uint i = 0; i < 4; i++) assert(count_bits(i) == (int)i.popcount());
}

fn void address_of_label() @test
{
	int a = 1;
	asm
	{
		leaq $rax, [&TARGET];
		jmp $rax;
		movl a, 5;
	TARGET:
		addl a, 1;
	}
	assert(a == 2);
}

fn int sum_steps(int count, int step, int* last_count) @noinline
{
	int sum = 0;
	int last = step;
	asm
	{
	LOOP:
		addl sum, step;
		decl count;
		movl last, count;
		jne LOOP;
	}
	*last_count = last;
	return sum;
}

// 'last' and 'step' start with the same value, but can't share a register because of the loop
fn void loop_keeps_input() @test
{
	int last;
	assert(sum_steps(4, 7, &last) == 28);
	assert(last == 0);
}

fn int fibonacci(int n) @noinline
{
	int a = 0;
	int b = 1;
	int t;
	asm
	{
	LOOP:
		cmpl n, 0;
		je DONE;
		movl t, a;
		addl t, b;
		movl a, b;
		movl b, t;
		decl n;
		jmp LOOP;
	DONE:
	}
	return a;
}

fn void loop_with_many_variables() @test
{
	assert(fibonacci(0) == 0);
	assert(fibonacci(1) == 1);
	assert(fibonacci(20) == 6765);
}

module test::inline_asm::other_module;

tlocal int thread_value;
int value = 1;
