#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <sys/mman.h>

#define DEBUG_REFCOUNT (false)

#include "types.c"
#include "bytearray.c"
#include "io.c"
#include "panic.c"


extern void effektMain();

// The arena of 64-byte object slots (see rts.ll): 4 GiB, followed by a page that may not be accessed, so
// that a program that runs out of slots stops at the first slot beyond the arena.
void* effekt_slot_bump;

static void initialize_slots(void) {
    size_t page = (size_t)getpagesize();
    size_t size = (size_t)4 << 30;
    char* arena = mmap(NULL, size + page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (arena == MAP_FAILED || mprotect(arena + size, page, PROT_NONE) != 0) {
        perror("effekt: mapping the object arena");
        exit(1);
    }
    effekt_slot_bump = arena;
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
