// #target: android-aarch64
module test;
import std::thread::os;

// Sizes and alignments from LP64 Bionic, bits/pthread_types.h.
$assert Pthread_attr_t::size == 56 && Pthread_attr_t::alignment == 8;
$assert Pthread_cond_t::size == 48 && Pthread_cond_t::alignment == 4;
$assert Pthread_condattr_t::size == 8;
$assert Pthread_key_t::size == 4;
$assert Pthread_mutex_t::size == 40 && Pthread_mutex_t::alignment == 4;
$assert Pthread_mutexattr_t::size == 8;
$assert Pthread_once_t::size == 4;
$assert Pthread_rwlock_t::size == 56 && Pthread_rwlock_t::alignment == 4;
$assert Pthread_rwlockattr_t::size == 8;
$assert Sem_t::size == 16;

fn void main() {}
