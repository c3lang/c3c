module std::thread::os @feat(FREEBSD);
import libc;

struct Usem2 @private {
	/*volatile*/ uint _count;
	uint              _flags;
}

struct Sem @private {
	uint  _magic;
	Usem2 _kern;
	uint  _padding;
}

typedef Sem_t = Sem;

const Sem_t* SEM_FAILED = (Sem_t*)(uptr)0;
const CUInt SEM_VALUE_MAX = 0x7fffffffu;

extern fn Sem_t* sem_open(ZString name, CInt oflag, ...);
extern fn CInt sem_init(Sem_t* sem, CInt pshared, CUInt value);
extern fn CInt sem_unlink(ZString name);
extern fn CInt sem_close(Sem_t* sem);
extern fn CInt sem_destroy(Sem_t* sem);
extern fn CInt sem_getvalue(Sem_t* /*restrict*/ sem, CInt* /*restrict*/ sval);
extern fn CInt sem_post(Sem_t* sem);
extern fn CInt sem_wait(Sem_t* sem);
extern fn CInt sem_trywait(Sem_t* sem);
extern fn CInt sem_timedwait(Sem_t* /*restrict*/ sem, TimeSpec* /*restrict*/ abs_timeout);
