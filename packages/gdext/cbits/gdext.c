/* The finalizer of a handle, and the stubs of custom callables. The finalizer
 * stays in C because the garbage collector runs it, and a finalizer must not
 * enter the Haskell runtime. The stubs are machine code which outlives this
 * library. The rest of the glue to the engine is in the Haskell modules. */
#include "gdext_queue.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* The finalizer of a handle. It must not call into the engine or the Haskell
 * runtime. */
void hs_gd_handle_finalizer(struct hs_gd_released *released, void *value) {
  (void)value;
  struct hs_gd_queue *queue = released->queue;
  /* Closing the queue waits for the finalizers which are running, so one which
   * sees the queue open finishes queuing before the close drains it. The
   * sequentially consistent operations order the increment before the read of
   * `open`. */
  __atomic_add_fetch(&queue->running, 1, __ATOMIC_SEQ_CST);
  if (__atomic_load_n(&queue->open, __ATOMIC_SEQ_CST)) {
    struct hs_gd_released *first =
        __atomic_load_n(&queue->first, __ATOMIC_RELAXED);
    do {
      released->next = first;
    } while (!__atomic_compare_exchange_n(&queue->first, &first, released, 1,
                                          __ATOMIC_RELEASE, __ATOMIC_RELAXED));
  } else {
    free(released);
  }
  __atomic_sub_fetch(&queue->running, 1, __ATOMIC_SEQ_CST);
}

/* Custom callables.
 *
 * A script may still hold a callable when the editor unloads the library to
 * reload it, and the engine then calls the functions of the callable, which are
 * gone. So the engine is given stubs instead, in memory which is mapped once for
 * the callbacks and never unmapped. A stub jumps to the function which its slot
 * holds. Unloading this library empties the slots, and an empty stub answers
 * that the callable is no longer valid. */

#if (defined(__linux__) || defined(__APPLE__)) &&                              \
    (defined(__x86_64__) || defined(__aarch64__))
#define HS_GD_STUBS 1
#endif

#ifdef HS_GD_STUBS
#include <sys/mman.h>

/* The slots are this far behind the code of their stubs. It is a multiple of
 * every page size, so that the code can be made executable on its own. */
#define HS_GD_STUB_DATA 0x10000

#define HS_GD_STRING_(x) #x
#define HS_GD_STRING(x) HS_GD_STRING_(x)

#ifdef __APPLE__
#define HS_GD_HIDDEN ".private_extern hs_gd_stubs_begin\n"
#else
#define HS_GD_HIDDEN                                                           \
  ".globl hs_gd_stubs_begin\n.hidden hs_gd_stubs_begin\n"
#endif

/* Each stub is this long, and they follow one another in the order of the
 * slots: call_func, is_valid_func, free_func and get_argument_count_func. There
 * is one symbol only, so that the linker keeps them together. */
#define HS_GD_STUB_SIZE 32

/* The stubs are only copied, never run where the assembler puts them. An empty
 * call_func sets the error of the call, its fifth argument, to
 * GDEXTENSION_CALL_ERROR_INSTANCE_IS_NULL (5). */
#if defined(__x86_64__)
#define HS_GD_JUMP(slot)                                                       \
  ".p2align 5\n"                                                               \
  "endbr64\n"                                                                  \
  "movq hs_gd_stubs_begin+" HS_GD_STRING(HS_GD_STUB_DATA) "+" #slot             \
  "(%rip), %rax\n"                                                             \
  "testq %rax, %rax\n"                                                         \
  "jz 1f\n"                                                                    \
  "jmpq *%rax\n"                                                               \
  "1:\n"

__asm__(".text\n"
        ".p2align 5\n" HS_GD_HIDDEN "hs_gd_stubs_begin:\n"
        HS_GD_JUMP(0) "movl $5, (%r8)\n"
                      "ret\n"
        HS_GD_JUMP(8) "xorl %eax, %eax\n"
                      "ret\n"
        HS_GD_JUMP(16) "ret\n"
        HS_GD_JUMP(24) "movb $0, (%rsi)\n"
                       "xorl %eax, %eax\n"
                       "ret\n"
        ".p2align 5\n");
#else
/* The offset is from the load to its slot: HS_GD_STUB_DATA, plus 8 per slot,
 * minus HS_GD_STUB_SIZE per stub. It is a number, as the assembler of macOS
 * takes no symbol with an offset here. */
#define HS_GD_JUMP(offset)                                                     \
  ".p2align 5\n"                                                               \
  "ldr x16, #" #offset "\n"                                                    \
  "cbz x16, 1f\n"                                                              \
  "br x16\n"                                                                   \
  "1:\n"

__asm__(".text\n"
        ".p2align 5\n" HS_GD_HIDDEN "hs_gd_stubs_begin:\n"
        HS_GD_JUMP(65536) "mov w9, #5\n"
                          "str w9, [x4]\n"
                          "ret\n"
        HS_GD_JUMP(65512) "mov w0, #0\n"
                          "ret\n"
        HS_GD_JUMP(65488) "ret\n"
        HS_GD_JUMP(65464) "strb wzr, [x1]\n"
                          "mov x0, #0\n"
                          "ret\n"
        ".p2align 5\n");
#endif

extern const char hs_gd_stubs_begin[] __asm__("hs_gd_stubs_begin");

/* The slots of one mapping, and the list of all of them. */
struct hs_gd_slots {
  void *functions[4];
  struct hs_gd_slots *next;
};

static struct hs_gd_slots *hs_gd_all_slots = 0;

__attribute__((destructor)) static void hs_gd_empty_stubs(void) {
  struct hs_gd_slots *slots =
      __atomic_load_n(&hs_gd_all_slots, __ATOMIC_ACQUIRE);
  for (; slots; slots = slots->next)
    for (int i = 0; i < 4; i++)
      __atomic_store_n(&slots->functions[i], (void *)0, __ATOMIC_RELEASE);
}
#endif

/* Replaces each of the four functions of a custom callable, in the order of the
 * slots, with a stub which jumps to it. They are left as they are on platforms
 * which have no stubs, and when the memory cannot be mapped. */
void hs_gd_callable_stubs(void **functions) {
#ifdef HS_GD_STUBS
  char *memory = mmap(0, 2 * HS_GD_STUB_DATA, PROT_READ | PROT_WRITE,
                      MAP_PRIVATE | MAP_ANON, -1, 0);
  if (memory == MAP_FAILED)
    return;
  size_t size = 4 * HS_GD_STUB_SIZE;
  memcpy(memory, hs_gd_stubs_begin, size);
  __builtin___clear_cache(memory, memory + size);
  if (mprotect(memory, HS_GD_STUB_DATA, PROT_READ | PROT_EXEC) != 0) {
    munmap(memory, 2 * HS_GD_STUB_DATA);
    return;
  }
  struct hs_gd_slots *slots = (struct hs_gd_slots *)(memory + HS_GD_STUB_DATA);
  for (int i = 0; i < 4; i++)
    slots->functions[i] = functions[i];
  slots->next = __atomic_load_n(&hs_gd_all_slots, __ATOMIC_RELAXED);
  while (!__atomic_compare_exchange_n(&hs_gd_all_slots, &slots->next, slots, 1,
                                      __ATOMIC_RELEASE, __ATOMIC_RELAXED))
    ;
  for (int i = 0; i < 4; i++)
    functions[i] = memory + i * HS_GD_STUB_SIZE;
#else
  (void)functions;
#endif
}
