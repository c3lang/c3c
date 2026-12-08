module std::nolibc @feat(NO_LIBC);

<* Enable no_libc C3 math codegen even with no libc *>
$featdef C3_MATH;

fn void __stack_chk_fail() @cname("__stack_chk_fail") @nostrip @noreturn @weak
{
	$$trap();
}

fn usz strlen(char* s) @cname("strlen") @nostrip @weak
{
	char* p = s;
	while (*p) p++;
	return (usz)(p - s);
}