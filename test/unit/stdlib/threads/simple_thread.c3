import std::thread;
import std::io;
import std::atomic;
import libc;

int a;

fn void testrun() @test
{
	Thread t;
	a = 0;
	t.create(fn int(void* arg) { a++; return 0; }, null)!!;
	assert(t.join()!! == 0);
	assert(a == 1);

	t.create(fn int(void* arg) { return 10; }, null)!!;
	assert(t.join()!! == 10);
}

fn void testrun_stack_size() @test
{
	Thread t;
	a = 0;
	t.create(fn int(void* arg) { a++; return 0; }, null, { .stack_size = 8 * 1024 * 1024 })!!;
	assert(t.join()!! == 0);
	assert(a == 1);
}


fn void testrun_set_priority() @test @feat(POSIX, WIN32)
{
	Thread t;
	a = 0;
	t.create(fn int(void* arg) {
		for (int i = 0; i < 500; i++) 
		{
			if (@atomic_load(a)) break;
			thread::sleep_ms(1);
		}
		return 0;
	}, null)!!;
	assert(t.set_priority(LOW));
	@atomic_store(a, 1);
	assert(t.join()!! == 0);
}

int arg_sum;
int threads_done;

fn void spawn_detached(iptr i) @noinline
{
	Thread t;
	t.create(fn int(void* arg) {
		atomic::fetch_add(&arg_sum, (int)(iptr)arg);
		atomic::fetch_add(&threads_done, 1);
		return 0;
	}, (void*)i)!!;
	t.detach();
}

// The new thread may not read its Thread once create() returns: here it is gone by then.
fn void testrun_detached_local() @test @feat(LINUX, ANDROID)
{
	const COUNT = 20000;
	arg_sum = 0;
	threads_done = 0;
	for (iptr i = 0; i < COUNT; i++) spawn_detached(i);
	while (@atomic_load(threads_done) < COUNT) thread::yield();
	assert(@atomic_load(arg_sum) == COUNT * (COUNT - 1) / 2);
}

fn void testrun_current_tid() @test @feat(LINUX, ANDROID)
{
	Thread t;
	t.create(fn int(void* arg) => (int)(thread::current().tid == (Pid_t)@syscall(libc::SYS_GETTID)), null)!!;
	assert(t.tid != 0);
	assert(t.join()!! == 1);
}


Mutex m_global;

fn void testrun_mutex()
{
	Thread[20] ts;
	a = 0;
	m_global.init()!!;
	foreach (&t : ts)
	{
		t.create(fn int(void* arg) {
			m_global.lock();
			defer m_global.unlock();
			a += 10;
			thread::sleep_ms(5);
			a *= 10;
			thread::sleep_ms(5);
			a /= 10;
			thread::sleep_ms(5);
			a -= 10;
			thread::sleep_ms(5);
			a++;
		    return 0;
		}, null)!!;
	}
	foreach (&t : ts)
    {
        assert(t.join()!! == 0);
    }
	assert(a == ts.len);
	m_global.destroy();
}

fn void testrun_mutex_try() @test
{
	Mutex m;
	m.init()!!;
	m.lock();
	assert(m.try_lock() == false);
	m.unlock();
	assert(m.try_lock() == true);
	m.unlock();
}


int val_mutex = 0;

fn void testrun_mutex_timeout() @test
{
	TimedMutex m;
	m.init()!!;
	m.lock();
	Thread t;
	val_mutex = 0;
	t.create(fn int(void* arg) {
		TimedMutex* m = arg;
		if (try m.lock_timeout(20))
        {
            val_mutex = 1;
		}
		else
		{
			val_mutex = 2;
		}
		return 0;
	}, &m)!!;
	t.join();
	assert(val_mutex == 2);
	m.unlock();
	m.lock_timeout(20)!!;
	m.unlock();
}

int x_once = 100;

fn void call_once()
{
	x_once += 100;
}

fn void testrun_once() @test
{
	OnceFlag once;
	once.call(&call_once);
	assert(x_once == 200);
	once.call(&call_once);
	assert(x_once == 200);
}
