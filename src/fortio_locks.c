#define _POSIX_C_SOURCE 200809L

#include <stddef.h>
#include <stdint.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#endif

#ifdef _WIN32
static CRITICAL_SECTION handle_table_mutex;
static INIT_ONCE handle_table_once = INIT_ONCE_STATIC_INIT;
#define WRITE_LOCK_COUNT 256
static CRITICAL_SECTION write_session_mutexes[WRITE_LOCK_COUNT];
static INIT_ONCE write_session_once = INIT_ONCE_STATIC_INIT;

static BOOL CALLBACK initialize_handle_table_mutex(
    PINIT_ONCE once, PVOID parameter, PVOID *context)
{
    (void)once;
    (void)parameter;
    (void)context;
    InitializeCriticalSection(&handle_table_mutex);
    return TRUE;
}

static BOOL CALLBACK initialize_write_session_mutex(
    PINIT_ONCE once, PVOID parameter, PVOID *context)
{
    size_t index;

    (void)once;
    (void)parameter;
    (void)context;
    for (index = 0; index < WRITE_LOCK_COUNT; ++index)
        InitializeCriticalSection(&write_session_mutexes[index]);
    return TRUE;
}
#else
static pthread_mutex_t handle_table_mutex;
static pthread_once_t handle_table_once = PTHREAD_ONCE_INIT;
#define WRITE_LOCK_COUNT 256
static pthread_mutex_t write_session_mutexes[WRITE_LOCK_COUNT];
static pthread_once_t write_session_once = PTHREAD_ONCE_INIT;

static void initialize_handle_table_mutex(void)
{
    pthread_mutexattr_t attributes;

    pthread_mutexattr_init(&attributes);
    pthread_mutexattr_settype(&attributes, PTHREAD_MUTEX_RECURSIVE);
    pthread_mutex_init(&handle_table_mutex, &attributes);
    pthread_mutexattr_destroy(&attributes);
}

static void initialize_write_session_mutex(void)
{
    size_t index;

    for (index = 0; index < WRITE_LOCK_COUNT; ++index)
        pthread_mutex_init(&write_session_mutexes[index], NULL);
}
#endif

void fortio_handle_table_lock(void)
{
#ifdef _WIN32
    InitOnceExecuteOnce(
        &handle_table_once, initialize_handle_table_mutex, NULL, NULL);
    EnterCriticalSection(&handle_table_mutex);
#else
    pthread_once(&handle_table_once, initialize_handle_table_mutex);
    pthread_mutex_lock(&handle_table_mutex);
#endif
}

void fortio_handle_table_unlock(void)
{
#ifdef _WIN32
    LeaveCriticalSection(&handle_table_mutex);
#else
    pthread_mutex_unlock(&handle_table_mutex);
#endif
}

int fortio_write_session_lock(const char *path)
{
    const unsigned char *cursor = (const unsigned char *)path;
    uint64_t hash = UINT64_C(1469598103934665603);
    int token;

    while (*cursor != '\0') {
        hash ^= *cursor++;
        hash *= UINT64_C(1099511628211);
    }
    token = (int)(hash % WRITE_LOCK_COUNT);
#ifdef _WIN32
    InitOnceExecuteOnce(
        &write_session_once, initialize_write_session_mutex, NULL, NULL);
    EnterCriticalSection(&write_session_mutexes[token]);
#else
    pthread_once(&write_session_once, initialize_write_session_mutex);
    pthread_mutex_lock(&write_session_mutexes[token]);
#endif
    return token;
}

void fortio_write_session_unlock(int token)
{
#ifdef _WIN32
    LeaveCriticalSection(&write_session_mutexes[token]);
#else
    pthread_mutex_unlock(&write_session_mutexes[token]);
#endif
}
