module std::thread::os @feat(LINUX);
import libc;

union Sem_t
{
	char[4 * CLong::size] __size;
	CLong                 __align;
}

const CUInt SEM_VALUE_MAX = 2147483647u;
const Sem_t* SEM_FAILED = (Sem_t*)(uptr)0;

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
