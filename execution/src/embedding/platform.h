// A runner and its workers use the same stack size on both platforms.
#define VM_STACK_SIZE (8 * 1024 * 1024)

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#include <process.h>

typedef HANDLE vm_thread;
typedef SRWLOCK vm_mutex;
typedef CONDITION_VARIABLE vm_cond;
typedef volatile LONG vm_flag;
#define VM_THREAD unsigned __stdcall
#define mutex_init InitializeSRWLock
#define mutex_destroy(m) ((void)0)
#define mutex_lock AcquireSRWLockExclusive
#define mutex_unlock ReleaseSRWLockExclusive
#define cond_init InitializeConditionVariable
#define cond_destroy(c) ((void)0)
#define cond_signal WakeConditionVariable
#define cond_broadcast WakeAllConditionVariable
#define cond_wait(c,m) SleepConditionVariableSRW(c, m, INFINITE, 0)
#define thread_is_self(t) (GetThreadId(t) == GetCurrentThreadId())
#define sleep_ms Sleep
#define close_library FreeLibrary

static int launch(vm_thread *t, unsigned (__stdcall *fn)(void *), void *arg) {
    *t = (HANDLE)_beginthreadex(NULL, VM_STACK_SIZE, fn, arg, STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
    return !*t;
}

static void thread_join(vm_thread t) {
    WaitForSingleObject(t, INFINITE);
    CloseHandle(t);
}

static uint64_t now_ns(void) {
    LARGE_INTEGER counter, freq;
    QueryPerformanceFrequency(&freq);
    QueryPerformanceCounter(&counter);
    return counter.QuadPart / freq.QuadPart * 1000000000ULL +
           counter.QuadPart % freq.QuadPart * 1000000000ULL / freq.QuadPart;
}

static int cond_wait_ns(vm_cond *c, vm_mutex *m, uint64_t ns) {
    return !SleepConditionVariableSRW(c, m, (DWORD)((ns + 999999) / 1000000), 0);
}

static char *strndup(const char *p, size_t len) {
    char *copy = malloc(len + 1);
    if (copy) {
        memcpy(copy, p, len);
        copy[len] = 0;
    }
    return copy;
}

#else
#include <unistd.h>
#include <time.h>
#include <fcntl.h>
#include <dlfcn.h>
#include <pthread.h>
#include <poll.h>
#include <errno.h>
#include <stdatomic.h>

typedef pthread_t vm_thread;
typedef pthread_mutex_t vm_mutex;
typedef pthread_cond_t vm_cond;
typedef atomic_bool vm_flag;
#define VM_THREAD void *
#define mutex_init(m) pthread_mutex_init(m, NULL)
#define mutex_destroy pthread_mutex_destroy
#define mutex_lock pthread_mutex_lock
#define mutex_unlock pthread_mutex_unlock
#define cond_init(c) pthread_cond_init(c, NULL)
#define cond_destroy pthread_cond_destroy
#define cond_signal pthread_cond_signal
#define cond_broadcast pthread_cond_broadcast
#define cond_wait pthread_cond_wait
#define thread_is_self(t) pthread_equal(t, pthread_self())
#define thread_join(t) pthread_join(t, NULL)
#define sleep_ms(ms) poll(NULL, 0, ms)
#define close_library dlclose

static int launch(vm_thread *t, void *(*fn)(void *), void *arg) {
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setstacksize(&attr, VM_STACK_SIZE);
    int rc = pthread_create(t, &attr, fn, arg);
    pthread_attr_destroy(&attr);
    return rc;
}

static uint64_t now_ns(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static int cond_wait_ns(vm_cond *c, vm_mutex *m, uint64_t ns) {
    struct timespec t;
    clock_gettime(CLOCK_REALTIME, &t);
    ns += t.tv_nsec;
    t.tv_sec += ns / 1000000000;
    t.tv_nsec = ns % 1000000000;
    return pthread_cond_timedwait(c, m, &t);
}
#endif
