module std::thread::os @feat(DARWIN);

typedef Sem_t = CInt;

const CUInt SEM_VALUE_MAX = 32767u;
const Sem_t* SEM_FAILED = (Sem_t*)(uptr)-1;

// sem_init, sem_destroy, sem_getvalue, sem_timedwait not implemented on Darwin
extern fn Sem_t* sem_open(ZString name, CInt oflag, ...);
extern fn CInt sem_unlink(ZString name);
extern fn CInt sem_close(Sem_t* sem);
extern fn CInt sem_post(Sem_t* sem);
extern fn CInt sem_wait(Sem_t* sem);
extern fn CInt sem_trywait(Sem_t* sem);
