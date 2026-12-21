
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

#if !defined(_BH_WINDOWS)
    pthread_mutex_init(&debug->lock, NULL);
    int *pipes = (int *)debug->state_change_pipes;
    if (pipe(pipes) != 0) {
        perror("debugger pipe");
        exit(1);
    }
#endif
}

void debug_host_start(debug_state_t *debug) {
    if (debug->debug_thread_running) return;

#if defined(_BH_WINDOWS)
    (void)debug;
    printf("[ovm] debug listener is not available on Windows\n");
#else
    struct sockaddr_un addr = { .sun_family = AF_UNIX };
    if (!debug->listen_path || strlen(debug->listen_path) >= sizeof(addr.sun_path)) {
        fprintf(stderr, "Invalid OVM debugger socket path\n");
        exit(1);
    }
    strcpy(addr.sun_path, debug->listen_path);
    int fd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (fd < 0 || bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        perror("OVM debugger bind");
        exit(1);
    }
    debug->listen_socket_fd = fd;
    debug->debug_thread_running = true;
    if (chmod(addr.sun_path, 0600) || listen(fd, 1) ||
        pthread_create(&debug->debug_thread, NULL, __debug_thread_entry, debug)) {
        unlink(addr.sun_path);
        fprintf(stderr, "Cannot start OVM debugger\n");
        exit(1);
    }
    debug->launched = true;
#endif
}

void debug_host_stop(debug_state_t *debug) {
#if defined(_BH_WINDOWS)
    debug->debug_thread_running = false;
#else
    if (!debug->launched) return;
    debug_lock(debug);
    debug->debug_thread_running = false;
    debug_unlock(debug);
    (void) write(debug->state_change_pipes[1], "x", 1);
    pthread_join(debug->debug_thread, NULL);
    close(debug->state_change_pipes[0]);
    close(debug->state_change_pipes[1]);
    debug->launched = false;
#endif
}

u32 debug_host_register_thread(debug_state_t *debug, ovm_state_t *ovm_state) {
    debug_thread_state_t *new_thread = bh_alloc(debug->alloc, sizeof(*new_thread));
    memset(new_thread, 0, sizeof(*new_thread));

    new_thread->ovm_state = ovm_state;
    debug_lock(debug);
    new_thread->run_count = debug->detached ? -1 : 0;
    new_thread->state = debug->detached ? debug_state_running : debug_state_starting;
    u32 id = debug->next_thread_id++;
    new_thread->id = id;
    new_thread->wait_semaphore = semaphore_create();
    new_thread->state_change_write_fd = debug->state_change_pipes[1];

    bh_arr_push(debug->threads, new_thread);
    ovm_state->debug = new_thread;
    debug_unlock(debug);
    return id;
}

void debug_host_unregister_thread(debug_state_t *debug, debug_thread_state_t *thread) {
    debug_lock(debug);
    bh_arr_each(debug_thread_state_t *, t, debug->threads) {
        if (*t != thread) continue;
        bh_arr_deleten(debug->threads, t - debug->threads, 1);
        break;
    }
    debug_unlock(debug);
#if defined(_BH_LINUX)
    sem_destroy(thread->wait_semaphore);
#elif defined(_BH_DARWIN)
    dispatch_release(*thread->wait_semaphore);
#elif defined(_BH_WINDOWS)
    CloseHandle(*thread->wait_semaphore);
#endif
    bh_free(bh_heap_allocator(), thread->wait_semaphore);
    bh_free(debug->alloc, thread);
}

void debug_host_destroy(debug_state_t *debug) {
    debug_host_stop(debug);
    while (bh_arr_length(debug->threads))
        debug_host_unregister_thread(debug, bh_arr_last(debug->threads));
    bh_arr_free(debug->threads);
    bh_arr_free(debug->breakpoints);
    bh_arena_free(&debug->tmp_arena);
#if !defined(_BH_WINDOWS)
    pthread_mutex_destroy(&debug->lock);
#endif
}
