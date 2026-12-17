module std::os::posix @feat(POSIX);
import std::thread;
import libc;

const PTHREAD_MUTEX_NORMAL = 0;
const PTHREAD_MUTEX_ERRORCHECK = env::LINUX || env::ANDROID || env::EMSCRIPTEN ? 2 : 1;
const PTHREAD_MUTEX_RECURSIVE = env::LINUX || env::ANDROID || env::EMSCRIPTEN ? 1 : 2;

alias PosixThreadFn = fn void*(void*);
typedef Pthread_t = void*;

extern fn Errno pthread_create(Pthread_t*, Pthread_attr_t*, PosixThreadFn, void*);
extern fn Errno pthread_cancel(Pthread_t*);
extern fn Errno pthread_detach(Pthread_t);
extern fn Errno pthread_equal(Pthread_t this, Pthread_t other);
extern fn void pthread_exit(void* value_ptr) @noreturn;
extern fn Errno pthread_join(Pthread_t, void** value_ptr);
extern fn Errno pthread_kill(Pthread_t, CInt sig);
extern fn CInt pthread_once(Pthread_once_t*, OnceFn);
extern fn Pthread_t pthread_self();
extern fn Errno pthread_setcancelstate(CInt state, CInt* oldstate);
extern fn Errno pthread_setcanceltype(CInt type, CInt* oldtype);
extern fn Errno pthread_testcancel();
extern fn Errno pthread_setschedparam(Pthread_t thread, CInt policy, Pthread_sched_param* param);
extern fn Errno pthread_getschedparam(Pthread_t thread, CInt* policy, Pthread_sched_param* param);

extern fn Errno pthread_attr_destroy(Pthread_attr_t*);
extern fn Errno pthread_attr_getinheritsched(Pthread_attr_t*, CInt*);
extern fn Errno pthread_attr_getschedparam(Pthread_attr_t*, Pthread_sched_param*);
extern fn Errno pthread_attr_getschedpolicy(Pthread_attr_t*, CInt*);
extern fn Errno pthread_attr_getscope(Pthread_attr_t*, CInt*);
extern fn Errno pthread_attr_getstacksize(Pthread_attr_t*, usz*);
extern fn Errno pthread_attr_getstackaddr(Pthread_attr_t*, void**);
extern fn Errno pthread_attr_getdetachstate(Pthread_attr_t*, CInt*);
extern fn Errno pthread_attr_init(Pthread_attr_t*);
extern fn Errno pthread_attr_setinheritsched(Pthread_attr_t*, CInt);
extern fn Errno pthread_attr_setschedparam(Pthread_attr_t*, Pthread_sched_param*);
extern fn Errno pthread_attr_setschedpolicy(Pthread_attr_t*, CInt);
extern fn Errno pthread_attr_setscope(Pthread_attr_t*, CInt);
extern fn Errno pthread_attr_setstacksize(Pthread_attr_t*, usz);
extern fn Errno pthread_attr_setstackaddr(Pthread_attr_t*, void*);
extern fn Errno pthread_attr_setdetachstate(Pthread_attr_t*, CInt);

extern fn Errno pthread_mutexattr_destroy(Pthread_mutexattr_t*);
extern fn Errno pthread_mutexattr_getprioceiling(Pthread_mutexattr_t*, CInt*);
extern fn Errno pthread_mutexattr_getprotocol(Pthread_mutexattr_t*, CInt*);
extern fn Errno pthread_mutexattr_gettype(Pthread_mutexattr_t*, CInt*);
extern fn Errno pthread_mutexattr_init(Pthread_mutexattr_t*);
extern fn Errno pthread_mutexattr_setprioceiling(Pthread_mutexattr_t*, CInt);
extern fn Errno pthread_mutexattr_setprotocol(Pthread_mutexattr_t*, CInt);
extern fn Errno pthread_mutexattr_settype(Pthread_mutexattr_t*, CInt);

extern fn Errno pthread_mutex_destroy(Pthread_mutex_t*);
extern fn Errno pthread_mutex_init(Pthread_mutex_t*, Pthread_mutexattr_t*);
extern fn Errno pthread_mutex_lock(Pthread_mutex_t*);
extern fn Errno pthread_mutex_trylock(Pthread_mutex_t*);
extern fn Errno pthread_mutex_unlock(Pthread_mutex_t*);

extern fn Errno pthread_condattr_destroy(Pthread_condattr_t*);
extern fn Errno pthread_condattr_init(Pthread_condattr_t*);

extern fn Errno pthread_cond_broadcast(Pthread_cond_t*);
extern fn Errno pthread_cond_destroy(Pthread_cond_t*);
extern fn Errno pthread_cond_init(Pthread_cond_t*, Pthread_condattr_t*);
extern fn Errno pthread_cond_signal(Pthread_cond_t*);
extern fn Errno pthread_cond_timedwait(Pthread_cond_t*, Pthread_mutex_t*, TimeSpec*);
extern fn Errno pthread_cond_wait(Pthread_cond_t*, Pthread_mutex_t*);

extern fn Errno pthread_rwlock_destroy(Pthread_rwlock_t*);
extern fn Errno pthread_rwlock_init(Pthread_rwlock_t*, Pthread_rwlockattr_t*);
extern fn Errno pthread_rwlock_rdlock(Pthread_rwlock_t*);
extern fn Errno pthread_rwlock_tryrdlock(Pthread_rwlock_t*);
extern fn Errno pthread_rwlock_trywrlock(Pthread_rwlock_t*);
extern fn Errno pthread_rwlock_unlock(Pthread_rwlock_t*);
extern fn Errno pthread_rwlock_wrlock(Pthread_rwlock_t*);

extern fn Errno pthread_rwlockattr_destroy(Pthread_rwlockattr_t*);
extern fn Errno pthread_rwlockattr_getpshared(Pthread_rwlockattr_t*, CInt*);
extern fn Errno pthread_rwlockattr_init(Pthread_rwlockattr_t*);
extern fn Errno pthread_rwlockattr_setpshared(Pthread_rwlockattr_t*, CInt);

extern fn Errno pthread_key_create(Pthread_key_t*, PosixThreadFn routine);
extern fn Errno pthread_key_delete(Pthread_key_t);
extern fn void* pthread_getspecific(Pthread_key_t);
extern fn Errno pthread_setspecific(Pthread_key_t, void* value_ptr);

extern fn Errno pthread_atfork(OnceFn prepare, OnceFn parent, OnceFn child);
extern fn void pthread_cleanup_pop(CInt execute);
extern fn void pthread_cleanup_push(PosixThreadFn routine, void* routine_arg);

extern fn int sched_yield();

struct Pthread_sched_param { int sched_priority;  char[4] __opaque @feat(DARWIN); }

module std::thread::os @feat(LINUX, ANDROID);

extern fn CInt sem_init(Sem_t* sem, CInt pshared, CUInt value);
extern fn CInt sem_wait(Sem_t* sem);
extern fn CInt sem_post(Sem_t* sem);
extern fn CInt sem_destroy(Sem_t* sem);

module std::thread::os @feat(POSIX) @feat(!LINUX) @feat(!NETBSD) @feat(!ANDROID);
typedef Pthread_attr_t = ulong[8];
typedef Pthread_cond_t = ulong[6];
typedef Pthread_condattr_t = ulong[8];
typedef Pthread_key_t = ulong;
typedef Pthread_mutex_t = ulong[8];
typedef Pthread_mutexattr_t = ulong[2];
typedef Pthread_once_t = ulong[2];
typedef Pthread_rwlock_t = ulong[25];
typedef Pthread_rwlockattr_t = ulong[3];

module std::thread::os @feat(ANDROID & ARCH_32_BIT);

// Bionic ILP32 sizes, bits/pthread_types.h.
typedef Pthread_attr_t = CInt[6]; // 24
typedef Pthread_cond_t = CInt;
typedef Pthread_condattr_t = CLong;
typedef Pthread_key_t = CInt;
typedef Pthread_mutex_t = CInt;
typedef Pthread_mutexattr_t = CLong;
typedef Pthread_once_t = CInt;
typedef Pthread_rwlock_t = CInt[10]; // 40
typedef Pthread_rwlockattr_t = CLong;

union Sem_t
{
	CUInt __private;
}

module std::thread::os @feat(ANDROID & ARCH_64_BIT);

// Bionic LP64 sizes, bits/pthread_types.h.
typedef Pthread_attr_t = ulong[7]; // 56
typedef Pthread_cond_t = CInt[12]; // 48
typedef Pthread_condattr_t = long;
typedef Pthread_key_t = CInt;
typedef Pthread_mutex_t = CInt[10]; // 40
typedef Pthread_mutexattr_t = long;
typedef Pthread_once_t = CInt;
typedef Pthread_rwlock_t = CInt[14]; // 56
typedef Pthread_rwlockattr_t = long;

union Sem_t
{
	CUInt[4] __private;
}

module std::thread::os @feat(LINUX);

// The pthread types are sized from the libc headers:
//   glibc: sysdeps/<arch>/nptl/bits/pthreadtypes-arch.h
//   musl:  include/alltypes.h.in
// Where glibc and musl disagree, the larger size is used so that the type is
// never smaller than the libc expects. The alignment follows glibc.
//
//          mutex  attr  mutexattr  condattr  cond  rwlock  rwlockattr  key  once
// aarch64     48    64          8         8    48      56           8    4     4
// x86_64      40    56          4         4    48      56           8    4     4
// riscv64     40    56          4         4    48      56           8    4     4
// riscv32     32    36          4         4    48      48           8    4     4
// i386        24    36          4         4    48      32           8    4     4

typedef Pthread_cond_t = ulong[6]; // 48
typedef Pthread_key_t = uint; // 4
typedef Pthread_once_t = int; // 4
union Sem_t
{
	char[32] __size;
	CLong __align;
}

module std::thread::os @feat(LINUX) @feat(AARCH64);
typedef Pthread_attr_t = ulong[8]; // 64
typedef Pthread_condattr_t = uint[2]; // 8
typedef Pthread_mutex_t = ulong[6]; // 48
typedef Pthread_mutexattr_t = uint[2]; // 8
typedef Pthread_rwlock_t = ulong[7]; // 56
typedef Pthread_rwlockattr_t = ulong; // 8

module std::thread::os @feat(LINUX) @feat(ARCH_64_BIT & !AARCH64);
typedef Pthread_attr_t = ulong[7]; // 56
typedef Pthread_condattr_t = uint; // 4
typedef Pthread_mutex_t = ulong[5]; // 40
typedef Pthread_mutexattr_t = uint; // 4
typedef Pthread_rwlock_t = ulong[7]; // 56
typedef Pthread_rwlockattr_t = ulong; // 8

module std::thread::os @feat(LINUX) @feat(RISCV32);
typedef Pthread_attr_t = uint[9]; // 36
typedef Pthread_condattr_t = uint; // 4
typedef Pthread_mutex_t = uint[8]; // 32
typedef Pthread_mutexattr_t = uint; // 4
typedef Pthread_rwlock_t = uint[12]; // 48
typedef Pthread_rwlockattr_t = uint[2]; // 8

module std::thread::os @feat(LINUX) @feat(ARCH_32_BIT & !RISCV32);
typedef Pthread_attr_t = uint[9]; // 36
typedef Pthread_condattr_t = uint; // 4
typedef Pthread_mutex_t = uint[6]; // 24
typedef Pthread_mutexattr_t = uint; // 4
typedef Pthread_rwlock_t = uint[8]; // 32
typedef Pthread_rwlockattr_t = uint[2]; // 8

module std::thread::os @feat(NETBSD);
typedef Pthread_attr_t = ulong[2];
typedef Pthread_cond_t = ulong[5];
typedef Pthread_condattr_t = ulong[2];
typedef Pthread_key_t = uint;
typedef Pthread_mutexattr_t = ulong[2];
typedef Pthread_rwlock_t = ulong[8];
typedef Pthread_rwlockattr_t = ulong[2];

typedef Pthread_mutex_t @feat(X86_64) = ulong[6];
typedef Pthread_once_t @feat(X86_64) = ulong[7];
typedef Pthread_mutex_t @feat(!X86_64) = ulong[5];
typedef Pthread_once_t @feat(!X86_64) = ulong[6];
