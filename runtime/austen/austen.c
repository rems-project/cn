// Runs Fulminate inside an Austen harness, through the hooks Fulminate already
// provides: its default allocator, failure callback and ownership state.

#include <assert.h>
#include <stdlib.h>
#include <string.h>

#include <cn-executable/utils.h>

// Defined by the Fulminate runtime but not declared in its headers.
extern struct cn_error_message_info *global_error_msg_info;
extern _Bool source_locs_mode;

/* Austen checks for leaks when the tested function returns, before any hook
   could release Fulminate's own memory. Austen does not track memory allocated
   by the before-each hook, so reserve a pool there and serve Fulminate from it.
   User allocations still go to malloc and are checked. */

#define SMALL_CLASSES 13 // Recycle allocations of up to 4 KiB

typedef union header {
  size_t small_class;
  union header *next;
  max_align_t align;
} header;

static char *pool;
static size_t pool_size;
static size_t pool_used;
static header *recycled[SMALL_CLASSES];

static void pool_reset(size_t max_bump_blocks, size_t bump_block_size) {
  if (!pool) {
    // The bump allocator's blocks, plus room for the ownership map and ghost
    // frames. The system commits pages only when they are used.
    pool_size =
        max_bump_blocks * (bump_block_size + sizeof(header)) + (64 << 20);
    while (!(pool = malloc(pool_size)) && pool_size > 1 << 20)
      pool_size /= 2;
    assert(pool && "cannot reserve memory for Fulminate");
  }
  pool_used = 0;
  memset(recycled, 0, sizeof(recycled));
}

static void *pool_malloc(size_t size) {
  size_t small_class = 0;
  while (small_class < SMALL_CLASSES && ((size_t)1 << small_class) < size)
    small_class++;
  if (small_class < SMALL_CLASSES) {
    size = (size_t)1 << small_class;
    header *free_block = recycled[small_class];
    if (free_block) {
      recycled[small_class] = free_block->next;
      free_block->small_class = small_class;
      return free_block + 1;
    }
  }

  size_t left = pool_size - pool_used;
  if (size > left || left - size < 2 * sizeof(header))
    return NULL;
  header *block = (header *)(pool + pool_used);
  pool_used += sizeof(header) +
               (size + sizeof(header) - 1) / sizeof(header) * sizeof(header);
  block->small_class = small_class;
  return block + 1;
}

static void *pool_calloc(size_t count, size_t size) {
  size_t bytes;
  if (__builtin_mul_overflow(count, size, &bytes))
    return NULL;
  void *p = pool_malloc(bytes);
  return p ? memset(p, 0, bytes) : NULL;
}

// Larger blocks are reclaimed by the next pool_reset.
static void pool_free(void *p) {
  if (!p)
    return;
  header *block = (header *)p - 1;
  size_t small_class = block->small_class;
  if (small_class < SMALL_CLASSES) {
    block->next = recycled[small_class];
    recycled[small_class] = block;
  }
}

static void failure(enum cn_failure_mode failure_mode,
                    enum spec_mode spec_mode) {
  if (failure_mode == CN_FAILURE_USER_ALLOC)
    return;
#ifdef __GLIBC__
  // Austen permits assertion failures, whose message is visible on replay.
  struct cn_error_message_info *info = global_error_msg_info;
  if (info)
    __assert_fail(source_locs_mode && info->cn_source_loc ? info->cn_source_loc
                                                          : "Fulminate check",
                  info->file_name, info->line_number, info->function_name);
#endif
  abort();
}

// Called by the generated before-each hook. The previous input may have been
// rejected or have crashed, so clean up here rather than in an after-each hook.
void cn_austen_before_each(struct fulm_init_config config) {
  // Zero means unset, as for fulminate_init. The pool needs the actual sizes,
  // so use the defaults of Fulminate's bump allocator.
  if (!config.max_bump_blocks)
    config.max_bump_blocks = 256;
  if (!config.bump_block_size)
    config.bump_block_size = 8 << 20;

  fulminate_destroy(1);
  pool_reset(config.max_bump_blocks, config.bump_block_size);
  fulm_default_alloc = (allocator){
      .malloc = pool_malloc, .calloc = pool_calloc, .free = pool_free};
  set_cn_failure_cb(failure);
  fulminate_init(config);

  // The harness owns all memory at depth zero, so that the tested function
  // takes ownership from its caller like any other call. The lower half of the
  // address space covers every user address, and the ownership map stores it
  // without splitting down to single addresses, unlike [0, SIZE_MAX).
  ownership_ghost_state_set(0, (size_t)1 << 63, 0, NULL);
}
