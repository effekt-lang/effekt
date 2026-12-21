#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <signal.h>
#include <sys/mman.h>

#define DEBUG_REFCOUNT (false)

#include "types.c"
#include "bytearray.c"
#include "io.c"
#include "panic.c"


extern void effektMain();

// Two arenas of slots (see rts.ll), one for objects and one for stacks and prompts. Each is EFFEKT_SLOT_ARENA bytes,
// a number with an optional suffix K, M or G (default 64G). Mapping them only reserves addresses: memory is used for
// the pages that slots are taken from. A page that may not be accessed follows each, so that a program that runs out
// of slots faults at the first slot beyond its arena; the handler below reports that and exits.
struct arena { void* bump; void* free[64]; };
struct arena effekt_objects;
struct arena effekt_stacks;

static char* object_guard;
static char* stack_guard;
static size_t slot_guard_size;
static char slot_full_message[160];
static size_t slot_full_message_length;

static void slot_fault(int number, siginfo_t* info, void* context) {
    (void)context;
    char* address = (char*)info->si_addr;
    if ((address >= object_guard && address < object_guard + slot_guard_size) ||
        (address >= stack_guard && address < stack_guard + slot_guard_size)) {
        ssize_t written = write(STDERR_FILENO, slot_full_message, slot_full_message_length);
        (void)written;
        _exit(1);
    }
    // any other fault: crash as without this handler
    signal(number, SIG_DFL);
}

static size_t slot_arena_size(void) {
    const char* setting = getenv("EFFEKT_SLOT_ARENA");
    if (setting == NULL) return (size_t)64 << 30;
    char* rest;
    unsigned long long size = strtoull(setting, &rest, 10);
    switch (*rest) {
        case 'K': case 'k': size <<= 10; rest++; break;
        case 'M': case 'm': size <<= 20; rest++; break;
        case 'G': case 'g': size <<= 30; rest++; break;
    }
    if (rest == setting || *rest != '\0' || size == 0) {
        fprintf(stderr, "effekt: EFFEKT_SLOT_ARENA=%s is not a size such as 512M or 64G\n", setting);
        exit(1);
    }
    return (size_t)size;
}

static void initialize_slots(void) {
    size_t page = (size_t)getpagesize();
    size_t size = (slot_arena_size() + page - 1) / page * page;
    int flags = MAP_PRIVATE | MAP_ANONYMOUS;
#ifdef MAP_NORESERVE
    flags |= MAP_NORESERVE;
#endif
    // objects, a guard page, stacks, a guard page
    char* arenas = mmap(NULL, 2 * (size + page), PROT_READ | PROT_WRITE, flags, -1, 0);
    if (arenas == MAP_FAILED || mprotect(arenas + size, page, PROT_NONE) != 0 ||
        mprotect(arenas + 2 * size + page, page, PROT_NONE) != 0) {
        perror("effekt: mapping the slot arenas");
        exit(1);
    }
    effekt_objects.bump = arenas;
    effekt_stacks.bump = arenas + size + page;
    object_guard = arenas + size;
    stack_guard = arenas + 2 * size + page;
    slot_guard_size = page;
    int length = snprintf(slot_full_message, sizeof slot_full_message,
        "effekt: a slot arena is full (%zu MiB); set EFFEKT_SLOT_ARENA to a larger size, such as 128G\n", size >> 20);
    slot_full_message_length = length < (int)sizeof slot_full_message ? (size_t)length : sizeof slot_full_message - 1;
    struct sigaction action = { 0 };
    action.sa_sigaction = slot_fault;
    action.sa_flags = SA_SIGINFO;
    sigemptyset(&action.sa_mask);
    sigaction(SIGSEGV, &action, NULL);
    sigaction(SIGBUS, &action, NULL);
}

int program_argc;
char** program_argv;

struct Pos c_get_arg(uint64_t idx) {
    if(idx < (uint64_t)program_argc) {
        return c_bytearray_from_nullterminated_string(program_argv[idx]);
    } else {
        return c_bytearray_new(0);
    }
}
uint64_t c_get_argc() {
    return program_argc;
}

int main(int argc, char *argv[]) {
    program_argc = argc;
    program_argv = argv;
    setvbuf(stdout, NULL, _IOLBF, BUFSIZ);
    initialize_slots();
    effektMain();
    uv_loop_t *loop = uv_default_loop();
    uv_run(loop, UV_RUN_DEFAULT);
    return uv_loop_close(loop);
}
