module std::thread::os @test @feat(POSIX);

import std::core::test;
import std::math;
import libc;

struct NamedSemState
{
	char[128] name;
	Sem_t* sem;
	bool created;

	TestFn setup_fn;
	TestFn teardown_fn;
}

NamedSemState named_state = {
	.setup_fn = fn void()
	{
		libc::snprintf(&named_state.name, named_state.name.len, "/c3_sem_open_%x", rand(0xFFFFFFF));
		named_state.sem = null;
		named_state.created = false;
	},
	.teardown_fn = fn void()
	{
		if (named_state.created)
		{
			(void)sem_unlink((ZString)&named_state.name);
			named_state.created = false;
		}
		if (named_state.sem != null && named_state.sem != SEM_FAILED)
		{
			(void)sem_close(named_state.sem);
			named_state.sem = null;
		}
	},
};

struct UnnamedSemState @feat(LINUX)
{
	Sem_t sem;
	bool initialized;

	TestFn setup_fn;
	TestFn teardown_fn;
}

UnnamedSemState unnamed_state @feat(LINUX) = {
	.setup_fn = fn void()
	{
		unnamed_state.initialized = false;
	},
	.teardown_fn = fn void()
	{
		if (unnamed_state.initialized)
		{
			(void)sem_destroy(&unnamed_state.sem);
			unnamed_state.initialized = false;
		}
	},
};

fn void test_sem_deprecated() @allow_deprecated @feat(DARWIN)
{
	Sem_t sem;
	CInt res, sval;

	libc::errno_set(Errno.OK);
	res = sem_init(&sem, 0, 0);
	assert(res == -1, "got %d; want -1", res);
	assert(libc::errno() == Errno.ENOSYS);

	libc::errno_set(Errno.OK);
	res = sem_destroy(&sem);
	assert(res == -1, "got %d; want -1", res);
	assert(libc::errno() == Errno.ENOSYS);

	libc::errno_set(Errno.OK);
	res = sem_getvalue(&sem, &sval);
	assert(res == -1, "got %d; want -1", res);
	assert(libc::errno() == Errno.ENOSYS);
}

fn void test_sem_named() @feat(DARWIN, LINUX)
{
	test::@setup(named_state.setup_fn, named_state.teardown_fn);

	libc::errno_set(Errno.OK);
	Sem_t* sem = sem_open((ZString)&named_state.name, libc::O_CREAT | libc::O_EXCL, (Mode_t)0o600, 0u);
	assert(sem != SEM_FAILED, "sem_open failed: errno=%d", (int)libc::errno());
	named_state.sem = sem;
	named_state.created = true;

	assert(sem_post(sem) == 0);
	assert(sem_trywait(sem) == 0);
	assert(sem_trywait(sem) == -1);

	CInt unlink_res = sem_unlink((ZString)&named_state.name);
	Errno unlink_errno = libc::errno();
	if (unlink_res == 0) named_state.created = false;
	assert(unlink_res == 0, "sem_unlink failed: errno=%d", (int)unlink_errno);

	CInt close_res = sem_close(sem);
	Errno close_errno = libc::errno();
	if (close_res == 0) named_state.sem = null;
	assert(close_res == 0, "sem_close failed: errno=%d", (int)close_errno);
}

fn void test_sem_unnamed() @feat(LINUX)
{
	test::@setup(unnamed_state.setup_fn, unnamed_state.teardown_fn);

	libc::errno_set(Errno.OK);
	CInt init_res = sem_init(&unnamed_state.sem, 0, 0u);
	assert(init_res == 0, "sem_init failed: errno=%d", (int)libc::errno());
	unnamed_state.initialized = true;

	assert(sem_post(&unnamed_state.sem) == 0);
	assert(sem_trywait(&unnamed_state.sem) == 0);
	assert(sem_trywait(&unnamed_state.sem) == -1);

	CInt destroy_res = sem_destroy(&unnamed_state.sem);
	Errno destroy_errno = libc::errno();
	if (destroy_res == 0) unnamed_state.initialized = false;
	assert(destroy_res == 0, "sem_destroy failed: errno=%d", (int)destroy_errno);
}
