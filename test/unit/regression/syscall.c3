module syscall_test @feat(DARWIN);

extern fn CInt pipe(CInt* fds);
extern fn sz write(CInt fd, void* data, sz len);
extern fn CInt close(CInt fd);

const uptr BASE = $feat(X86_64) ??? 0x2000000 : 0;
const uptr READ = BASE + 3;
const uptr CLOSE = BASE + 6;
const uptr GETPID = BASE + 20;

fn uptr keep_registers(uptr number, uptr a, uptr b, uptr c, uptr d, uptr e) @noinline
{
	@syscall(number);
	return a + b * 10 + c * 100 + d * 1000 + e * 10000;
}

fn uptr keep_arguments(uptr number, uptr a, uptr b, uptr c) @noinline
{
	@syscall(number, a, b, c);
	return a + b * 10 + c * 100;
}

fn int keep_flags(uptr number, uptr fd, uptr a, uptr b) @noinline
{
	uptr diff = a - b;
	@syscall(number, fd, diff);
	if (a < b) return 1000;
	return 2000;
}

fn void registers() @test
{
	assert(keep_registers(GETPID, 1, 2, 3, 4, 5) == 54321);
	assert(keep_arguments(GETPID, 1, 2, 3) == 321);
}

fn void flags() @test
{
	// The carry flag is cleared on success and set on errors.
	assert(keep_flags(GETPID, 0, 1, 2) == 1000);
	assert(keep_flags(GETPID, 0, 2, 1) == 2000);
	assert(keep_flags(CLOSE, ~(uptr)0, 1, 2) == 1000);
	assert(keep_flags(CLOSE, ~(uptr)0, 2, 1) == 2000);
}

fn void memory() @test
{
	CInt[2] fds;
	assert(pipe(&fds) == 0);
	defer
	{
		close(fds[0]);
		close(fds[1]);
	}
	long nine = 9;
	assert(write(fds[1], &nine, 8) == 8);
	long value = 1;
	@syscall(READ, (uptr)fds[0], (uptr)&value, 8);
	assert(value == 9);
}
