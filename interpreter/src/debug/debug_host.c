
#ifdef _WIN32
#include <winsock2.h>
#include <afunix.h>
#include <process.h>
#endif
#include "ovm_debug.h"
#include "vm.h"
#if !defined(_BH_WINDOWS)
#include <sys/socket.h>
#include <sys/un.h>
#include <sys/stat.h>
#endif

void debug_host_init(debug_state_t *debug, struct ovm_engine_t *ovm_engine) {
    memset(debug, 0, sizeof(*debug));
    debug->alloc = bh_heap_allocator();
    debug->ovm_engine = ovm_engine;

    bh_arena_init(&debug->tmp_arena, bh_heap_allocator(), 16 * 1024);
    debug->tmp_alloc = bh_arena_allocator(&debug->tmp_arena);

    debug->info = NULL;

    debug->threads = NULL;
    debug->next_thread_id = 1;
    bh_arr_new(debug->alloc, debug->threads, 4);

    debug->listen_socket_fd = 0;
    debug->client_fd = 0;

#ifdef _BH_WINDOWS
    InitializeCriticalSection(&debug->threads_lock);
    WSADATA wsa;
    if (WSAStartup(MAKEWORD(2, 2), &wsa) == 0) {
        debug->state_changed = CreateEventW(NULL, FALSE, FALSE, NULL);
        if (!debug->state_changed) WSACleanup();
    }
#else
    pthread_mutex_init(&debug->threads_lock, NULL);
    debug->state_change_pipes[0] = debug->state_change_pipes[1] = -1;
    int *pipes = (int *)debug->state_change_pipes;
    if (pipe(pipes) != 0) {
        printf("[ERROR] Failed to create thread notification pipes.\n");
    }
#endif
}

#ifdef _BH_WINDOWS
static unsigned __stdcall start_debugger(void *data) {
    __debug_thread_entry(data);
    return 0;
}
#endif

void debug_host_start(debug_state_t *debug) {
    if (debug->debug_thread_running) return;
    struct sockaddr_un addr = { .sun_family = AF_UNIX };
    if (!debug->listen_path || strlen(debug->listen_path) >= sizeof(addr.sun_path)) return;
    strcpy(addr.sun_path, debug->listen_path);
#ifdef _BH_WINDOWS
    if (!debug->state_changed) return;
    SOCKET fd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (fd == INVALID_SOCKET) return;
#else
    if (debug->state_change_pipes[0] < 0) return;
    int fd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (fd < 0) return;
#endif
    debug->listen_socket_fd = fd;
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr))) goto fail;
    debug->debug_thread_running = true;
#ifdef _BH_WINDOWS
    if (!listen(fd, 1))
        debug->debug_thread = (HANDLE)_beginthreadex(NULL, 0, start_debugger, debug, 0, NULL);
    if (debug->debug_thread) {
#else
    if (!chmod(addr.sun_path, 0600) && !listen(fd, 1) &&
        !pthread_create(&debug->debug_thread, NULL, __debug_thread_entry, debug)) {
#endif
        debug->launched = true;
        return;
    }
    debug->debug_thread_running = false;
#ifdef _BH_WINDOWS
    closesocket(fd);
    DeleteFileA(addr.sun_path);
    return;
fail:
    closesocket(fd);
#else
    unlink(addr.sun_path);
fail:
    close(fd);
#endif
}

void debug_host_notify(debug_state_t *debug) {
#ifdef _BH_WINDOWS
    SetEvent(debug->state_changed);
#else
    (void)write(debug->state_change_pipes[1], "x", 1);
#endif
}

void debug_host_stop(debug_state_t *debug) {
    debug->debug_thread_running = false;
    if (!debug->launched) return;
    debug->launched = false;
    debug_host_notify(debug);
#ifdef _BH_WINDOWS
    WaitForSingleObject(debug->debug_thread, INFINITE);
    CloseHandle(debug->debug_thread);
#else
    pthread_join(debug->debug_thread, NULL);
#endif
}

u32 debug_host_register_thread(debug_state_t *debug, ovm_state_t *ovm_state) {
    debug_thread_state_t *new_thread = bh_alloc(debug->alloc, sizeof(*new_thread));
    memset(new_thread, 0, sizeof(*new_thread));

    new_thread->state = debug_state_starting;
    new_thread->ovm_state = ovm_state;
    new_thread->run_count = 0;                    // Start threads in stopped state.

    ovm_mutex_lock(&debug->threads_lock);
    u32 id = debug->next_thread_id++;
    new_thread->id = id;

    char name_buf[256];
    bh_bprintf(name_buf, 256, "/ovm_thread_%d", new_thread->id);
    new_thread->wait_semaphore = semaphore_create(name_buf, O_CREAT, 0664, 0);

    bh_arr_push(debug->threads, new_thread);
    ovm_state->debug = new_thread;
    ovm_mutex_unlock(&debug->threads_lock);
    return id;
}

debug_thread_state_t *debug_host_lookup_thread(debug_state_t *debug, u32 id) {
    bh_arr_each(debug_thread_state_t *, pthread, debug->threads) {
        if ((*pthread)->id == id) return *pthread;
    }
    return NULL;
}


void debug_host_unregister_thread(debug_state_t *debug, debug_thread_state_t *thread) {
    ovm_mutex_lock(&debug->threads_lock);
    fori (i, 0, bh_arr_length(debug->threads)) {
        if (debug->threads[i] != thread) continue;
        bh_arr_deleten(debug->threads, i, 1);
        break;
    }
    ovm_mutex_unlock(&debug->threads_lock);
#ifdef _BH_WINDOWS
    CloseHandle(*thread->wait_semaphore);
#elif defined(_BH_LINUX)
    sem_destroy(thread->wait_semaphore);
#else
    dispatch_release(*thread->wait_semaphore);
#endif
    bh_free(debug->alloc, thread->wait_semaphore);
    bh_free(debug->alloc, thread);
}

void debug_host_destroy(debug_state_t *debug) {
    debug_host_stop(debug);
#if !defined(_BH_WINDOWS)
    if ((int)debug->state_change_pipes[0] >= 0) {
        close(debug->state_change_pipes[0]);
        close(debug->state_change_pipes[1]);
    }
#else
    if (debug->state_changed) {
        CloseHandle(debug->state_changed);
        WSACleanup();
    }
#endif
    while (bh_arr_length(debug->threads))
        debug_host_unregister_thread(debug, bh_arr_last(debug->threads));
#ifdef _BH_WINDOWS
    DeleteCriticalSection(&debug->threads_lock);
#else
    pthread_mutex_destroy(&debug->threads_lock);
#endif
    bh_arr_free(debug->threads);
    bh_arr_free(debug->breakpoints);
    bh_arena_free(&debug->tmp_arena);
}
