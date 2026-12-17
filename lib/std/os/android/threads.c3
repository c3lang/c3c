module std::thread::os @feat(ANDROID);
import libc;

struct Sem_t
{
	CUInt   count;
	CInt[3] __reserved @feat(ARCH_64_BIT);
}

const CUInt SEM_VALUE_MAX = 0x3fffffffu;
const Sem_t* SEM_FAILED = (Sem_t*)(uptr)0;

// sem_open, sem_unlink, sem_close not implemented on Android
extern fn CInt sem_init(Sem_t* sem, CInt pshared, CUInt value);
extern fn CInt sem_destroy(Sem_t* sem);
extern fn CInt sem_getvalue(Sem_t* sem, CInt* sval);
extern fn CInt sem_post(Sem_t* sem);
extern fn CInt sem_wait(Sem_t* sem);
extern fn CInt sem_trywait(Sem_t* sem);
extern fn CInt sem_timedwait(Sem_t* sem, TimeSpec* abs_timeout);
