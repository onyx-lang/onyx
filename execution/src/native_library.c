#ifdef ONYX_RUNTIME_LIBRARY
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#else
#include <dlfcn.h>
#endif
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#define ONYX_NO_SHORT_NAMES
#include "bh.h"
#include "native_library.h"

#ifdef ONYX_USE_OVM
extern const OnyxLibrary *onyx_library_get_ovm(void);
#endif

#if defined(_BH_WINDOWS)
#define LIB_SUFFIX ".dll"
#elif defined(_BH_DARWIN)
#define LIB_SUFFIX ".dylib"
#else
#define LIB_SUFFIX ".so"
#endif

// A distributed executable can carry its libraries in a sibling lib/.
// Resolve the actual executable, independent of cwd and argv[0].
int onyx_library_directory(char *dir, size_t capacity) {
    const char *root = getenv("ONYX_PATH");
    if (root && *root) {
        int n = snprintf(dir, capacity, "%s/lib", root);
        return n > 0 && (size_t)n < capacity;
    }

#ifdef _BH_WINDOWS
    DWORD len = GetModuleFileNameA(NULL, dir, (DWORD)capacity);
    if (!len || len >= capacity) return 0;
    char *slash = strrchr(dir, '\\');
    if (!slash || slash - dir + 5 > capacity) return 0;
    strcpy(slash + 1, "lib");
    return 1;
#elif defined(_BH_DARWIN) || defined(_BH_LINUX)
    #ifdef _BH_DARWIN
        char path[4096];
        uint32_t size = sizeof(path);
        if (_NSGetExecutablePath(path, &size)) return 0;
        char *exe = realpath(path, NULL);
    #else
        char *exe = realpath("/proc/self/exe", NULL);
    #endif
    if (!exe) return 0;
    char *slash = strrchr(exe, '/');
    if (slash) *slash = 0;
    int n = slash ? snprintf(dir, capacity, "%s/lib", exe) : -1;
    free(exe);
    return n > 0 && (size_t)n < capacity;
#else
    return 0;
#endif
}

#ifdef _BH_WINDOWS
// Search beside the library for dependencies such as onyx.dll.
static HMODULE open_dll(const char *path) {
    char full[4096];
    DWORD len = path ? GetFullPathNameA(path, sizeof(full), full, NULL) : 0;
    if (!len || len >= sizeof(full)) return NULL;
    return LoadLibraryExA(full, NULL, LOAD_WITH_ALTERED_SEARCH_PATH);
}
#endif

// The CLI and native executables also contain statically linked libraries.
// Resolve both entry points against the same handle, opening a DSO only once.
static void *open_process_library(char *path, const char *symbol, const char *fallback, char **resolved) {
#ifdef _BH_WINDOWS
    HMODULE self = GetModuleHandleA(NULL);
    if (GetProcAddress(self, symbol) || (fallback && GetProcAddress(self, fallback))) return self;
    void *handle = open_dll(path);
#else
    void *self = dlopen(NULL, RTLD_LAZY);
    if (self) {
        if (dlsym(self, symbol) || (fallback && dlsym(self, fallback))) return self;
        dlclose(self);
    }
    void *handle = dlopen(path, RTLD_LAZY);
    if (!handle) printf("dlopen(): %s\n", dlerror());
#endif
    if (handle && resolved) *resolved = path;
    return handle;
}

void *library_symbol(void *handle, const char *name) {
    if (!handle) return NULL;
#ifdef _BH_WINDOWS
    return GetProcAddress(handle, name);
#else
    return dlsym(handle, name);
#endif
}

#ifdef USE_FFI
// FFI imports resolve only against the requested library. Do not
// silently bind a same-named symbol from the executable or another DSO.
static void *open_ffi_path(const char *path) {
#ifdef _BH_WINDOWS
    return open_dll(path);
#else
    return dlopen(path, RTLD_NOW | RTLD_LOCAL);
#endif
}

int ffi_tracing(void) {
    const char *flag = getenv("ONYX_TRACE_FFI");
    return flag && !strcmp(flag, "1");
}

void *open_ffi_library(const char *path, char **paths, int required, char **resolved) {
    if (!path || !*path) return NULL;
    // Bindgen encodes overrides in Linux, Darwin, Windows order. Select
    // here so one Wasm module can be moved between compatible hosts.
    char platform[4096];
    if (!strncmp(path, "onyx:platform:", 14)) {
        if (strlen(path + 14) >= sizeof(platform)) return NULL;
        strcpy(platform, path + 14);
        char *darwin = strchr(platform, '|');
        if (!darwin) return NULL;
        *darwin++ = 0;
        char *windows = strchr(darwin, '|');
        if (!windows) return NULL;
        *windows++ = 0;
#ifdef _BH_WINDOWS
        path = windows;
#elif defined(_BH_DARWIN)
        path = darwin;
#else
        path = platform;
#endif
        if (!*path) return NULL;
    }
    int explicit_path = strchr(path, '/') || strchr(path, '\\');
    int trace = ffi_tracing();
#if defined(_BH_WINDOWS)
    const char *os = "windows";
#elif defined(_BH_DARWIN)
    const char *os = "darwin";
#else
    const char *os = "linux";
#endif
#if defined(__aarch64__) || defined(_M_ARM64)
    const char *arch = "arm64";
#else
    const char *arch = "x86_64";
#endif
    char decorated[4096];
    const char *names[] = {path, NULL};
    if (!explicit_path && !strchr(path, '.')) {
#ifdef _BH_WINDOWS
        const char *prefix = "";
#else
        const char *prefix = "lib";
#endif
        int n = snprintf(decorated, sizeof(decorated), "%s%s" LIB_SUFFIX, prefix, path);
        if (n > 0 && n < (int)sizeof(decorated)) {
            names[0] = decorated;
            names[1] = path;
        }
    }
    // Keep OS loader errors for required imports. Optional probes are
    // silent unless tracing was explicitly requested.
    bh_buffer attempts;
    if (required) bh_buffer_init(&attempts, bh_heap_allocator(), 256);
    int dirs = explicit_path ? 0 : bh_arr_length(paths);
    for (int dir = 0; dir <= dirs; dir++) {
        for (int i = 0; i < 2 && names[i]; i++) {
            char full[4096];
            const char *candidate = names[i];
            if (dir < dirs) {
                int n = snprintf(full, sizeof(full), "%s/%s", paths[dir], candidate);
                if (n <= 0 || n >= (int) sizeof(full)) continue;
                candidate = full;
            }
#ifdef _BH_WINDOWS
            void *handle = dir == dirs && !explicit_path ? LoadLibraryA(candidate) : open_ffi_path(candidate);
            DWORD code = handle ? 0 : GetLastError();
#else
            void *handle = open_ffi_path(candidate);
#endif
            if (handle) {
                *resolved = bh_strdup(bh_heap_allocator(), candidate);
                if (trace) fprintf(stderr, "[ffi] loaded %s\n", candidate);
                if (required) bh_buffer_free(&attempts);
                return handle;
            }
            if (!trace && !required) continue;
#ifdef _BH_WINDOWS
            char message[512];
            if (!FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
                    NULL, code, 0, message, sizeof(message), NULL))
                snprintf(message, sizeof(message), "Windows loader error %lu", code);
            const char *error = message;
#else
            const char *error = dlerror();
            if (!error) error = "unknown loader error";
#endif
            if (trace) {
                fprintf(stderr, "[ffi] tried %s\n", candidate);
                if (dir == dirs && (i == 1 || !names[1])) fprintf(stderr, "[ffi] %s\n", error);
            }
            else {
                bh_buffer_append(&attempts, "  ", 2);
                bh_buffer_append(&attempts, candidate, strlen(candidate));
                if (dir == dirs && (i == 1 || !names[1])) {
                    bh_buffer_append(&attempts, "\nLoader error: ", 15);
                    bh_buffer_append(&attempts, error, strlen(error));
                }
                bh_buffer_write_byte(&attempts, '\n');
            }
        }
    }
    if (required) {
        fprintf(stderr, "Unable to load native library '%s' on %s_%s\n", path, os, arch);
        if (attempts.length) fwrite(attempts.data, 1, attempts.length, stderr);
        bh_buffer_free(&attempts);
    }
    return NULL;
}

void *open_legacy_ffi_library(char *path, const char *name) {
    return open_process_library(path, name, NULL, NULL);
}
#endif

void close_native_library(void *handle) {
#ifdef _BH_WINDOWS
    if (handle != GetModuleHandleA(NULL)) FreeLibrary(handle);
#else
    dlclose(handle);
#endif
}

// Embedded VMs search explicit paths before the installation and never
// resolve symbols from the host executable.
static void *open_vm_library(const char *name, const char *const *options, const char *const *paths) {
    char path[4096], root[4096];
    const char *env = getenv("ONYX_PATH");
    const char *defaults[4] = {0};
    int n = 0;
    if (onyx_library_directory(root, sizeof(root))) defaults[n++] = root;
    if (!env || !*env) defaults[n++] = "./lib";
    defaults[n] = ".";
    const char *const *groups[] = {options, paths, defaults};
    bool absolute = *name == '/' || *name == '\\' || (name[0] && name[1] == ':');
    for (int i = 0; i < 3; i++) {
        for (const char *const *dir = groups[i]; dir && *dir; dir++) {
            if (absolute) snprintf(path, sizeof(path), "%s" LIB_SUFFIX, name);
            else snprintf(path, sizeof(path), "%s/%s" LIB_SUFFIX, *dir, name);
#ifdef _BH_WINDOWS
            void *handle = open_dll(path);
#else
            void *handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
#endif
            if (handle || absolute) return handle;
        }
    }
    return NULL;
}

static const char *read_descriptor(NativeLibrary *lib, const OnyxLibrary *descriptor) {
    const char *invalid = "Incompatible native library descriptor";
    const size_t required = offsetof(OnyxLibrary, functions) + sizeof(descriptor->functions);
    if (!descriptor || descriptor->abi_version != ONYX_LIBRARY_ABI_VERSION ||
        descriptor->struct_size < required || !descriptor->functions) return invalid;
    for (WasmFuncDefinition **p = descriptor->functions; *p; p++) {
        if (!(*p)->func) return invalid;
    }
    lib->functions = descriptor->functions;
    return NULL;
}

const char *load_native_library(NativeLibrary *lib, char *name, char **paths, const onyx_run_options_t *vm) {
    *lib = (NativeLibrary){0};
    if (!strcmp(name, "ovm")) {
#ifdef ONYX_USE_OVM
        return read_descriptor(lib, onyx_library_get_ovm());
#else
        // Wasmer ignores the built-in OVM entry in the module.
        return NULL;
#endif
    }

    const char *base = strrchr(name, '/');
#ifdef _BH_WINDOWS
    const char *backslash = strrchr(name, '\\');
    if (backslash && (!base || backslash > base)) base = backslash;
#endif
    base = base ? base + 1 : name;
    char symbol[4096], legacy[sizeof("onyx_library_") + 256];
    snprintf(symbol, sizeof(symbol), "onyx_library_get_%s", base);
    if (vm) {
        lib->handle = open_vm_library(name, vm->paths, (const char *const *)paths);
    } else {
        snprintf(legacy, sizeof(legacy), "onyx_library_%s", base);
        bh_allocator alloc = bh_heap_allocator();
        char *path = bh_lookup_file(name, ".", LIB_SUFFIX, (const char **)paths, NULL, alloc);
        lib->handle = open_process_library(path, symbol, legacy, &lib->path);
        if (!lib->path) bh_free(alloc, path);
    }

    // Never fall back to a legacy initializer after finding an invalid descriptor.
    OnyxLibraryGetter get = library_symbol(lib->handle, symbol);
    if (get) return read_descriptor(lib, get());
    if (vm) return "missing library or VM-compatible entry point";
    lib->legacy = library_symbol(lib->handle, legacy);
    return lib->legacy ? NULL : "missing native library entry point";
}
#endif
