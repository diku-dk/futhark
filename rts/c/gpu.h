// Start of gpu.h

// Generic functions that use our tiny GPU abstraction layer.  The
// entire context must be defined before this header is included.  In
// particular we expect the following functions to be available:

static int gpu_free_actual(struct futhark_context *ctx, gpu_mem mem);
static int gpu_alloc_actual(struct futhark_context *ctx, size_t size, gpu_mem *mem_out);
int gpu_launch_kernel(struct futhark_context* ctx,
                      gpu_kernel kernel,
                      const char *name, const char *provenance,
                      const int32_t grid[3],
                      const int32_t block[3],
                      unsigned int shared_mem_bytes,
                      int num_args,
                      void* args[num_args],
                      size_t args_sizes[num_args]);
int gpu_memcpy(struct futhark_context* ctx, const char* provenance,
               gpu_mem dst, int64_t dst_offset,
               gpu_mem src, int64_t src_offset,
               int64_t nbytes);
int gpu_scalar_from_device(struct futhark_context* ctx, const char* provenance,
                           void *dst,
                           gpu_mem src, size_t offset, size_t size);
int gpu_scalar_to_device(struct futhark_context* ctx, const char* provenance,
                         gpu_mem dst, size_t offset, size_t size,
                         void *src);
void gpu_create_kernel(struct futhark_context *ctx,
                       gpu_kernel* kernel,
                       const char* name);

static void gpu_init_log(struct futhark_context *ctx) {
  if (ctx->cfg->logging) {
    fprintf(ctx->log, "Default block size: %ld\n", (long)ctx->cfg->gpu.default_block_size);
    fprintf(ctx->log, "Default grid size: %ld\n", (long)ctx->cfg->gpu.default_grid_size);
    fprintf(ctx->log, "Default tile size: %ld\n", (long)ctx->cfg->gpu.default_tile_size);
    fprintf(ctx->log, "Default register tile size: %ld\n", (long)ctx->cfg->gpu.default_reg_tile_size);
    fprintf(ctx->log, "Default cache: %ld\n", (long)ctx->cfg->gpu.default_cache);
    fprintf(ctx->log, "Default registers: %ld\n", (long)ctx->cfg->gpu.default_registers);
    fprintf(ctx->log, "Default threshold: %ld\n", (long)ctx->cfg->gpu.default_threshold);
    fprintf(ctx->log, "Max thread block size: %ld\n", (long)ctx->max_thread_block_size);
    fprintf(ctx->log, "Max grid size: %ld\n", (long)ctx->max_grid_size);
    fprintf(ctx->log, "Max tile size: %ld\n", (long)ctx->max_tile_size);
    fprintf(ctx->log, "Max threshold: %ld\n", (long)ctx->max_threshold);
    fprintf(ctx->log, "Max shared memory: %ld\n", (long)ctx->max_shared_memory);
    fprintf(ctx->log, "Max registers: %ld\n", (long)ctx->max_registers);
    fprintf(ctx->log, "Max cache: %ld\n", (long)ctx->max_cache);
    fprintf(ctx->log, "Lockstep width: %ld\n", (long)ctx->lockstep_width);
  }
}

// Generic GPU command line options.

void futhark_context_config_set_default_thread_block_size(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_block_size = size;
  cfg->gpu.default_block_size_changed = 1;
}

void futhark_context_config_set_default_group_size(struct futhark_context_config *cfg, int size) {
  futhark_context_config_set_default_thread_block_size(cfg, size);
}

void futhark_context_config_set_default_grid_size(struct futhark_context_config *cfg, int num) {
  cfg->gpu.default_grid_size = num;
  cfg->gpu.default_grid_size_changed = 1;
}

void futhark_context_config_set_default_num_groups(struct futhark_context_config *cfg, int num) {
  futhark_context_config_set_default_grid_size(cfg, num);
}

void futhark_context_config_set_default_tile_size(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_tile_size = size;
  cfg->gpu.default_tile_size_changed = 1;
}

void futhark_context_config_set_default_reg_tile_size(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_reg_tile_size = size;
}

void futhark_context_config_set_default_cache(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_cache = size;
}

void futhark_context_config_set_default_registers(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_registers = size;
}

void futhark_context_config_set_default_threshold(struct futhark_context_config *cfg, int size) {
  cfg->gpu.default_threshold = size;
}

int futhark_context_config_set_tuning_param(struct futhark_context_config *cfg,
                                            const char *param_name,
                                            size_t new_value) {
  for (int i = 0; i < NUM_TUNING_PARAMS; i++) {
    if (strcmp(param_name, cfg->tuning_params[i].name) == 0) {
      cfg->tuning_params[i].val = new_value;
      cfg->tuning_params[i].set = true;
      return 0;
    }
  }
  if (strcmp(param_name, "default_thread_block_size") == 0 ||
      strcmp(param_name, "default_group_size") == 0) {
    cfg->gpu.default_block_size = new_value;
    return 0;
  }
  if (strcmp(param_name, "default_grid_size") == 0 ||
      strcmp(param_name, "default_num_groups") == 0) {
    cfg->gpu.default_grid_size = new_value;
    cfg->gpu.default_grid_size_changed = 1;
    return 0;
  }
  if (strcmp(param_name, "default_threshold") == 0) {
    cfg->gpu.default_threshold = new_value;
    return 0;
  }
  if (strcmp(param_name, "default_tile_size") == 0) {
    cfg->gpu.default_tile_size = new_value;
    return 0;
  }
  if (strcmp(param_name, "default_reg_tile_size") == 0) {
    cfg->gpu.default_reg_tile_size = new_value;
    return 0;
  }
  if (strcmp(param_name, "default_cache") == 0) {
    cfg->gpu.default_cache = new_value;
    return 0;
  }
  if (strcmp(param_name, "default_shared_memory") == 0) {
    cfg->gpu.default_shared_memory = new_value;
    return 0;
  }

  return 1;
}

// End of GPU command line optiopns.

// Max number of thead blocks we allow along the second or third
// dimension for transpositions.
#define MAX_TR_THREAD_BLOCKS 65535

struct builtin_kernels {
  // We have a lot of ways to transpose arrays.
  gpu_kernel map_transpose_1b;
  gpu_kernel map_transpose_1b_low_height;
  gpu_kernel map_transpose_1b_low_width;
  gpu_kernel map_transpose_1b_small;
  gpu_kernel map_transpose_1b_large;
  gpu_kernel map_transpose_2b;
  gpu_kernel map_transpose_2b_low_height;
  gpu_kernel map_transpose_2b_low_width;
  gpu_kernel map_transpose_2b_small;
  gpu_kernel map_transpose_2b_large;
  gpu_kernel map_transpose_4b;
  gpu_kernel map_transpose_4b_low_height;
  gpu_kernel map_transpose_4b_low_width;
  gpu_kernel map_transpose_4b_small;
  gpu_kernel map_transpose_4b_large;
  gpu_kernel map_transpose_8b;
  gpu_kernel map_transpose_8b_low_height;
  gpu_kernel map_transpose_8b_low_width;
  gpu_kernel map_transpose_8b_small;
  gpu_kernel map_transpose_8b_large;

  // And a few ways of copying.
  gpu_kernel lmad_copy_1b;
  gpu_kernel lmad_copy_2b;
  gpu_kernel lmad_copy_4b;
  gpu_kernel lmad_copy_8b;
};

struct builtin_kernels* init_builtin_kernels(struct futhark_context* ctx) {
  struct builtin_kernels *kernels = malloc(sizeof(struct builtin_kernels));

  gpu_create_kernel(ctx, &kernels->map_transpose_1b, "map_transpose_1b");
  gpu_create_kernel(ctx, &kernels->map_transpose_1b_large, "map_transpose_1b_large");
  gpu_create_kernel(ctx, &kernels->map_transpose_1b_low_height, "map_transpose_1b_low_height");
  gpu_create_kernel(ctx, &kernels->map_transpose_1b_low_width, "map_transpose_1b_low_width");
  gpu_create_kernel(ctx, &kernels->map_transpose_1b_small, "map_transpose_1b_small");

  gpu_create_kernel(ctx, &kernels->map_transpose_2b, "map_transpose_2b");
  gpu_create_kernel(ctx, &kernels->map_transpose_2b_large, "map_transpose_2b_large");
  gpu_create_kernel(ctx, &kernels->map_transpose_2b_low_height, "map_transpose_2b_low_height");
  gpu_create_kernel(ctx, &kernels->map_transpose_2b_low_width, "map_transpose_2b_low_width");
  gpu_create_kernel(ctx, &kernels->map_transpose_2b_small, "map_transpose_2b_small");

  gpu_create_kernel(ctx, &kernels->map_transpose_4b, "map_transpose_4b");
  gpu_create_kernel(ctx, &kernels->map_transpose_4b_large, "map_transpose_4b_large");
  gpu_create_kernel(ctx, &kernels->map_transpose_4b_low_height, "map_transpose_4b_low_height");
  gpu_create_kernel(ctx, &kernels->map_transpose_4b_low_width, "map_transpose_4b_low_width");
  gpu_create_kernel(ctx, &kernels->map_transpose_4b_small, "map_transpose_4b_small");

  gpu_create_kernel(ctx, &kernels->map_transpose_8b, "map_transpose_8b");
  gpu_create_kernel(ctx, &kernels->map_transpose_8b_large, "map_transpose_8b_large");
  gpu_create_kernel(ctx, &kernels->map_transpose_8b_low_height, "map_transpose_8b_low_height");
  gpu_create_kernel(ctx, &kernels->map_transpose_8b_low_width, "map_transpose_8b_low_width");
  gpu_create_kernel(ctx, &kernels->map_transpose_8b_small, "map_transpose_8b_small");

  gpu_create_kernel(ctx, &kernels->lmad_copy_1b, "lmad_copy_1b");
  gpu_create_kernel(ctx, &kernels->lmad_copy_2b, "lmad_copy_2b");
  gpu_create_kernel(ctx, &kernels->lmad_copy_4b, "lmad_copy_4b");
  gpu_create_kernel(ctx, &kernels->lmad_copy_8b, "lmad_copy_8b");

  return kernels;
}

void free_builtin_kernels(struct futhark_context* ctx, struct builtin_kernels* kernels) {
  gpu_free_kernel(ctx, kernels->map_transpose_1b);
  gpu_free_kernel(ctx, kernels->map_transpose_1b_large);
  gpu_free_kernel(ctx, kernels->map_transpose_1b_low_height);
  gpu_free_kernel(ctx, kernels->map_transpose_1b_low_width);
  gpu_free_kernel(ctx, kernels->map_transpose_1b_small);

  gpu_free_kernel(ctx, kernels->map_transpose_2b);
  gpu_free_kernel(ctx, kernels->map_transpose_2b_large);
  gpu_free_kernel(ctx, kernels->map_transpose_2b_low_height);
  gpu_free_kernel(ctx, kernels->map_transpose_2b_low_width);
  gpu_free_kernel(ctx, kernels->map_transpose_2b_small);

  gpu_free_kernel(ctx, kernels->map_transpose_4b);
  gpu_free_kernel(ctx, kernels->map_transpose_4b_large);
  gpu_free_kernel(ctx, kernels->map_transpose_4b_low_height);
  gpu_free_kernel(ctx, kernels->map_transpose_4b_low_width);
  gpu_free_kernel(ctx, kernels->map_transpose_4b_small);

  gpu_free_kernel(ctx, kernels->map_transpose_8b);
  gpu_free_kernel(ctx, kernels->map_transpose_8b_large);
  gpu_free_kernel(ctx, kernels->map_transpose_8b_low_height);
  gpu_free_kernel(ctx, kernels->map_transpose_8b_low_width);
  gpu_free_kernel(ctx, kernels->map_transpose_8b_small);

  gpu_free_kernel(ctx, kernels->lmad_copy_1b);
  gpu_free_kernel(ctx, kernels->lmad_copy_2b);
  gpu_free_kernel(ctx, kernels->lmad_copy_4b);
  gpu_free_kernel(ctx, kernels->lmad_copy_8b);

  free(kernels);
}

static int gpu_alloc(struct futhark_context *ctx, FILE *log,
                     size_t min_size, const char *tag,
                     gpu_mem *mem_out, size_t *size_out) {
  if (min_size < sizeof(int)) {
    min_size = sizeof(int);
  }

  // Round up the allocation to be at least divisible by 4, because that is
  // assumed by the code generator.
  min_size = (min_size+3) & ~3;

  gpu_mem* memptr;
  if (free_list_find(&ctx->gpu_free_list, min_size, tag, size_out, (fl_mem*)&memptr) == 0) {
    // Successfully found a free block.  Is it big enough?
    if (*size_out >= min_size) {
      if (ctx->cfg->debugging) {
        fprintf(log, "No need to allocate: Found a block in the free list.\n");
      }
      *mem_out = *memptr;
      free(memptr);
      return FUTHARK_SUCCESS;
    } else {
      if (ctx->cfg->debugging) {
        fprintf(log, "Found a free block, but it was too small.\n");
      }
      int error = gpu_free_actual(ctx, *memptr);
      free(memptr);
      if (error != FUTHARK_SUCCESS) {
        return error;
      }
    }
  }

  *size_out = min_size;

  // We have to allocate a new block from the driver.  If the
  // allocation does not succeed, then we might be in an out-of-memory
  // situation.  We now start freeing things from the free list until
  // we think we have freed enough that the allocation will succeed.
  // Since we don't know how far the allocation is from fitting, we
  // have to check after every deallocation.  This might be pretty
  // expensive.  Let's hope that this case is hit rarely.

  if (ctx->cfg->debugging) {
    fprintf(log, "Actually allocating the desired block.\n");
  }

  int error = gpu_alloc_actual(ctx, min_size, mem_out);

  while (error == FUTHARK_OUT_OF_MEMORY) {
    if (ctx->cfg->debugging) {
      fprintf(log, "Out of GPU memory: releasing entry from the free list...\n");
    }
    gpu_mem* memptr;
    if (free_list_first(&ctx->gpu_free_list, (fl_mem*)&memptr) == 0) {
      gpu_mem mem = *memptr;
      free(memptr);
      error = gpu_free_actual(ctx, mem);
      if (error != FUTHARK_SUCCESS) {
        return error;
      }
    } else {
      break;
    }
    error = gpu_alloc_actual(ctx, min_size, mem_out);
  }

  if (error == FUTHARK_OUT_OF_MEMORY) {
    set_error(ctx, msgprintf("Failed to allocate %lld bytes of GPU memory.\n",
                             (long long)min_size));
  }

  return error;
}

static int gpu_free(struct futhark_context *ctx,
                    gpu_mem mem, size_t size, const char *tag) {
  gpu_mem* memptr = malloc(sizeof(gpu_mem));
  *memptr = mem;
  free_list_insert(&ctx->gpu_free_list, size, (fl_mem)memptr, tag);
  return FUTHARK_SUCCESS;
}

static int gpu_free_all(struct futhark_context *ctx) {
  free_list_pack(&ctx->gpu_free_list);
  gpu_mem* memptr;
  while (free_list_first(&ctx->gpu_free_list, (fl_mem*)&memptr) == 0) {
    gpu_mem mem = *memptr;
    free(memptr);
    int error = gpu_free_actual(ctx, mem);
    if (error != FUTHARK_SUCCESS) {
      return error;
    }
  }

  return FUTHARK_SUCCESS;
}

static int gpu_map_transpose(struct futhark_context* ctx,
                             const char* provenance,
                             gpu_kernel kernel_default,
                             gpu_kernel kernel_low_height,
                             gpu_kernel kernel_low_width,
                             gpu_kernel kernel_small,
                             gpu_kernel kernel_large,
                             const char *name, size_t elem_size,
                             gpu_mem dst, int64_t dst_offset,
                             gpu_mem src, int64_t src_offset,
                             const struct lmad_transpose *tr) {
  int64_t k = tr->num_arrays;
  int64_t n = tr->rows;
  int64_t m = tr->cols;
  int64_t mulx = TR_BLOCK_DIM / n;
  int64_t muly = TR_BLOCK_DIM / m;
  int64_t strides[4] = { tr->dst_array_stride, tr->dst_row_stride,
                         tr->src_array_stride, tr->src_row_stride };
  int32_t mulx32 = mulx;
  int32_t muly32 = muly;
  int32_t k32 = k;
  int32_t n32 = n;
  int32_t m32 = m;
  int32_t strides32[4] = { strides[0], strides[1], strides[2], strides[3] };

  // Bounds on the magnitude of every partial index computed by the
  // kernels, used to decide whether 32-bit arithmetic suffices.
  int64_t dst_extent = dst_offset
    + (k-1) * llabs(tr->dst_array_stride)
    + (m-1) * llabs(tr->dst_row_stride) + n;
  int64_t src_extent = src_offset
    + (k-1) * llabs(tr->src_array_stride)
    + (n-1) * llabs(tr->src_row_stride) + m;

  gpu_kernel kernel = kernel_default;
  int32_t grid[3];
  int32_t block[3];

  void* args[15];
  size_t args_sizes[15] = {
    sizeof(int64_t), // dst_offset
    sizeof(int64_t), // src_offset
    sizeof(int32_t), // num_arrays
    sizeof(int32_t), // x_elems
    sizeof(int32_t), // y_elems
    sizeof(int32_t), // dst_array_stride
    sizeof(int32_t), // dst_row_stride
    sizeof(int32_t), // src_array_stride
    sizeof(int32_t), // src_row_stride
    sizeof(int32_t), // mulx
    sizeof(int32_t), // muly
    sizeof(int32_t), // repeat_1
    sizeof(int32_t), // repeat_2
    sizeof(gpu_mem), // dst
    sizeof(gpu_mem)  // src
  };

  args[0] = &dst_offset;
  args[1] = &src_offset;
  args[13] = &dst;
  args[14] = &src;

  if (dst_extent <= 2147483647L && src_extent <= 2147483647L) {
    if (m <= TR_BLOCK_DIM/2 && n <= TR_BLOCK_DIM/2) {
      if (ctx->logging) { fprintf(ctx->log, "Using small kernel\n"); }
      kernel = kernel_small;
      grid[0] = ((k * n * m) + (TR_BLOCK_DIM*TR_BLOCK_DIM) - 1) / (TR_BLOCK_DIM*TR_BLOCK_DIM);
      grid[1] = 1;
      grid[2] = 1;
      block[0] = TR_BLOCK_DIM*TR_BLOCK_DIM;
      block[1] = 1;
      block[2] = 1;
    } else if (m <= TR_BLOCK_DIM/2 && TR_BLOCK_DIM < n) {
      if (ctx->logging) { fprintf(ctx->log, "Using low-width kernel\n"); }
      kernel = kernel_low_width;
      int64_t x_elems = m;
      int64_t y_elems = (n + muly - 1) / muly;
      grid[0] = (x_elems + TR_BLOCK_DIM - 1) / TR_BLOCK_DIM;
      grid[1] = (y_elems + TR_BLOCK_DIM - 1) / TR_BLOCK_DIM;
      grid[2] = k;
      block[0] = TR_BLOCK_DIM;
      block[1] = TR_BLOCK_DIM;
      block[2] = 1;
    } else if (n <= TR_BLOCK_DIM/2 && TR_BLOCK_DIM < m) {
      if (ctx->logging) { fprintf(ctx->log, "Using low-height kernel\n"); }
      kernel = kernel_low_height;
      int64_t x_elems = (m + mulx - 1) / mulx;
      int64_t y_elems = n;
      grid[0] = (x_elems + TR_BLOCK_DIM - 1) / TR_BLOCK_DIM;
      grid[1] = (y_elems + TR_BLOCK_DIM - 1) / TR_BLOCK_DIM;
      grid[2] = k;
      block[0] = TR_BLOCK_DIM;
      block[1] = TR_BLOCK_DIM;
      block[2] = 1;
    } else {
      if (ctx->logging) { fprintf(ctx->log, "Using default kernel\n"); }
      kernel = kernel_default;
      grid[0] = (m+TR_TILE_DIM-1)/TR_TILE_DIM;
      grid[1] = (n+TR_TILE_DIM-1)/TR_TILE_DIM;
      grid[2] = k;
      block[0] = TR_TILE_DIM;
      block[1] = TR_TILE_DIM/TR_ELEMS_PER_THREAD;
      block[2] = 1;
    }
    args[2] = &k32;
    args[3] = &m32;
    args[4] = &n32;
    for (int i = 0; i < 4; i++) { args[5+i] = &strides32[i]; }
    args[9] = &mulx32;
    args[10] = &muly32;
  } else {
    if (ctx->logging) { fprintf(ctx->log, "Using large kernel\n"); }
    kernel = kernel_large;
    grid[0] = (m+TR_TILE_DIM-1)/TR_TILE_DIM;
    grid[1] = (n+TR_TILE_DIM-1)/TR_TILE_DIM;
    grid[2] = k;
    block[0] = TR_TILE_DIM;
    block[1] = TR_TILE_DIM/TR_ELEMS_PER_THREAD;
    block[2] = 1;
    args[2] = &k;
    args[3] = &m;
    args[4] = &n;
    for (int i = 0; i < 4; i++) { args[5+i] = &strides[i]; }
    args[9] = &mulx;
    args[10] = &muly;
    for (int i = 2; i < 11; i++) { args_sizes[i] = sizeof(int64_t); }
  }

  // Cap the number of thead blocks we launch and figure out how many
  // repeats we need alongside each dimension.
  int32_t repeat_1 = grid[1] / MAX_TR_THREAD_BLOCKS;
  int32_t repeat_2 = grid[2] / MAX_TR_THREAD_BLOCKS;
  grid[1] = repeat_1 > 0 ? MAX_TR_THREAD_BLOCKS : grid[1];
  grid[2] = repeat_2 > 0 ? MAX_TR_THREAD_BLOCKS : grid[2];
  args[11] = &repeat_1;
  args[12] = &repeat_2;
  args_sizes[11] = sizeof(repeat_1);
  args_sizes[12] = sizeof(repeat_2);

  if (ctx->logging) {
    fprintf(ctx->log, "\n");
  }

  return gpu_launch_kernel(ctx, kernel, name, provenance, grid, block,
                           TR_TILE_DIM*(TR_TILE_DIM+1)*elem_size,
                           sizeof(args)/sizeof(args[0]), args, args_sizes);
}

#define GEN_MAP_TRANSPOSE_GPU2GPU(NAME, ELEM_TYPE)                      \
  static int map_transpose_gpu2gpu_##NAME                               \
  (struct futhark_context* ctx, const char* provenance,                 \
   gpu_mem dst, int64_t dst_offset,                                     \
   gpu_mem src, int64_t src_offset,                                     \
   const struct lmad_transpose *tr)                                     \
  {                                                                     \
    return                                                              \
      gpu_map_transpose                                                 \
      (ctx,                                                             \
       provenance,                                                      \
       ctx->kernels->map_transpose_##NAME,                              \
       ctx->kernels->map_transpose_##NAME##_low_height,                 \
       ctx->kernels->map_transpose_##NAME##_low_width,                  \
       ctx->kernels->map_transpose_##NAME##_small,                      \
       ctx->kernels->map_transpose_##NAME##_large,                      \
       "map_transpose_" #NAME, sizeof(ELEM_TYPE),                       \
       dst, dst_offset, src, src_offset, tr);                           \
  }

static int gpu_lmad_copy(struct futhark_context* ctx, const char* provenance,
                         gpu_kernel kernel, int r,
                         gpu_mem dst, int64_t dst_offset, int64_t dst_strides[r],
                         gpu_mem src, int64_t src_offset, int64_t src_strides[r],
                         int64_t shape[r]) {
  if (r > 8) {
    set_error(ctx, strdup("Futhark runtime limitation:\nCannot copy array of greater than rank 8.\n"));
    return 1;
  }

  int64_t n = 1;
  for (int i = 0; i < r; i++) { n *= shape[i]; }

  void* args[6+(8*3)];
  size_t args_sizes[6+(8*3)];

  args[28] = &dst;
  args_sizes[28] = sizeof(gpu_mem);
  args[29] = &src;
  args_sizes[29] = sizeof(gpu_mem);

  args[0] = &dst_offset;
  args_sizes[0] = sizeof(dst_offset);
  args[1] = &src_offset;
  args_sizes[1] = sizeof(src_offset);
  args[2] = &n;
  args_sizes[2] = sizeof(n);
  args[3] = &r;
  args_sizes[3] = sizeof(r);

  int64_t zero = 0;

  // To improve the odds of coalesced memory accesses, we pass the dimensions in
  // order of increasing source stride, and secondarily destination stride, as
  // uncoalesced reads are much more costly than uncoalesced writes.
  int perm[8];
  for (int i = 0; i < r; i++) {
    int j = i;
    while (j > 0 &&
           (llabs(src_strides[perm[j-1]]) > llabs(src_strides[i])
            || (llabs(src_strides[perm[j-1]]) == llabs(src_strides[i])
                && llabs(dst_strides[perm[j-1]]) > llabs(dst_strides[i])))) {
      perm[j] = perm[j-1];
      j--;
    }
    perm[j] = i;
  }

  for (int i = 0; i < 8; i++) {
    args_sizes[4+i*3] = sizeof(int64_t);
    args_sizes[4+i*3+1] = sizeof(int64_t);
    args_sizes[4+i*3+2] = sizeof(int64_t);
    if (i < r) {
      args[4+i*3] = &shape[perm[i]];
      args[4+i*3+1] = &dst_strides[perm[i]];
      args[4+i*3+2] = &src_strides[perm[i]];
    } else {
      args[4+i*3] = &zero;
      args[4+i*3+1] = &zero;
      args[4+i*3+2] = &zero;
    }
  }
  const size_t w = 256; // XXX: hardcoded thread block size.

  return gpu_launch_kernel(ctx, kernel, "copy_lmad_dev_to_dev", provenance,
                           (const int32_t[3]) {(n+w-1)/w,1,1},
                           (const int32_t[3]) {w,1,1},
                           0, 6+(8*3), args, args_sizes);
}

#define GEN_LMAD_COPY_ELEMENTS_GPU2GPU(NAME, ELEM_TYPE)                 \
  static int lmad_copy_elements_gpu2gpu_##NAME                          \
  (struct futhark_context* ctx, const char* provenance,                 \
   int r,                                                               \
   gpu_mem dst, int64_t dst_offset, int64_t dst_strides[r],             \
   gpu_mem src, int64_t src_offset, int64_t src_strides[r],             \
   int64_t shape[r]) {                                                  \
    return gpu_lmad_copy(ctx, provenance,                               \
                         ctx->kernels->lmad_copy_##NAME,                \
                         r,                                             \
                         dst, dst_offset, dst_strides,                  \
                         src, src_offset, src_strides,                  \
                         shape);                                        \
  }                                                                     \

#define GEN_LMAD_COPY_GPU2GPU(NAME, ELEM_TYPE)                          \
  static int lmad_copy_gpu2gpu_##NAME                                   \
  (struct futhark_context* ctx, const char* provenance,                 \
   int r,                                                               \
   gpu_mem dst, int64_t dst_offset, int64_t dst_strides[r],             \
   gpu_mem src, int64_t src_offset, int64_t src_strides[r],             \
   int64_t shape[r]) {                                                  \
    log_copy(ctx, "GPU to GPU", provenance, r, dst_offset, dst_strides, \
             src_offset, src_strides, shape);                           \
    int64_t size = 1;                                                   \
    for (int i = 0; i < r; i++) { size *= shape[i]; }                   \
    if (size == 0) { return FUTHARK_SUCCESS; }                          \
    struct lmad_transpose tr;                                           \
    if (lmad_map_tr(&tr, r, dst_strides, src_strides, shape)) {         \
      log_transpose(ctx, &tr);                                          \
      return map_transpose_gpu2gpu_##NAME                               \
        (ctx, provenance, dst, dst_offset, src, src_offset, &tr);       \
    } else if (lmad_memcpyable(r, dst_strides, src_strides, shape)) {   \
      if (ctx->logging) {                                               \
        lock_lock(&ctx->log_lock);                                      \
        fprintf(ctx->log, "## Flat copy\n\n");                          \
        lock_unlock(&ctx->log_lock);                                    \
      }                                                                 \
      return gpu_memcpy(ctx,                                            \
                        provenance,                                     \
                        dst, dst_offset*sizeof(ELEM_TYPE),              \
                        src, src_offset*sizeof(ELEM_TYPE),              \
                        size * sizeof(ELEM_TYPE));                      \
    } else {                                                            \
      if (ctx->logging) {                                               \
        lock_lock(&ctx->log_lock);                                      \
        fprintf(ctx->log, "## General copy\n\n");                       \
        lock_unlock(&ctx->log_lock);                                    \
      }                                                                 \
      return lmad_copy_elements_gpu2gpu_##NAME                          \
        (ctx, provenance,                                               \
         r,                                                             \
         dst, dst_offset, dst_strides,                                  \
         src, src_offset, src_strides,                                  \
         shape);                                                        \
    }                                                                   \
  }

// We can only do memcpy-like transfers between CPU and GPU, so to handle
// strided arrays we go through a staging buffer that represents the array in
// row-major order.
struct staging {
  int64_t strides[8]; // Row-major.
  size_t nbytes;
  unsigned char *host;
  gpu_mem gpu;
  size_t gpu_size;
};

static int staging_alloc(struct futhark_context *ctx, struct staging *s,
                         size_t elem_size, int r, int64_t shape[r]) {
  if (r > 8) {
    set_error(ctx, strdup("Futhark runtime limitation:\nCannot copy array of greater than rank 8.\n"));
    return 1;
  }
  int64_t n = 1;
  for (int i = r-1; i >= 0; i--) {
    s->strides[i] = n;
    n *= shape[i];
  }
  s->nbytes = n * elem_size;
  s->host = malloc(s->nbytes);
  if (s->host == NULL) {
    set_error(ctx, msgprintf("Failed to allocate %lld bytes of host memory.\n",
                             (long long)s->nbytes));
    return FUTHARK_OUT_OF_MEMORY;
  }
  int error = gpu_alloc(ctx, ctx->log, s->nbytes, "staging", &s->gpu, &s->gpu_size);
  if (error != FUTHARK_SUCCESS) {
    free(s->host);
  }
  return error;
}

static void staging_free(struct futhark_context *ctx, struct staging *s) {
  gpu_free(ctx, s->gpu, s->gpu_size, "staging");
  free(s->host);
}

#define GEN_LMAD_COPY_HOST2GPU(NAME, ELEM_TYPE)                         \
  static int lmad_copy_host2gpu_##NAME                                  \
  (struct futhark_context* ctx, const char* provenance, bool sync,      \
   int r,                                                               \
   gpu_mem dst, int64_t dst_offset, int64_t dst_strides[r],             \
   unsigned char* src, int64_t src_offset, int64_t src_strides[r],      \
   int64_t shape[r]) {                                                  \
    log_copy(ctx, "Host to GPU", provenance, r, dst_offset, dst_strides, \
             src_offset, src_strides, shape);                           \
    int64_t size = sizeof(ELEM_TYPE);                                   \
    for (int i = 0; i < r; i++) { size *= shape[i]; }                   \
    if (size == 0) { return FUTHARK_SUCCESS; }                          \
    if (lmad_memcpyable(r, dst_strides, src_strides, shape)) {          \
      if (ctx->logging) {                                               \
        lock_lock(&ctx->log_lock);                                      \
        fprintf(ctx->log, "## Flat copy\n\n");                          \
        lock_unlock(&ctx->log_lock);                                    \
      }                                                                 \
      return memcpy_host2gpu(ctx, provenance, sync,                     \
                             dst, dst_offset*sizeof(ELEM_TYPE),         \
                             src, src_offset*sizeof(ELEM_TYPE),         \
                             size);                                     \
    }                                                                   \
    if (ctx->logging) {                                                 \
      lock_lock(&ctx->log_lock);                                        \
      fprintf(ctx->log, "## General copy\n\n");                         \
      lock_unlock(&ctx->log_lock);                                      \
    }                                                                   \
    struct staging s;                                                   \
    int error = staging_alloc(ctx, &s, sizeof(ELEM_TYPE), r, shape);    \
    if (error != FUTHARK_SUCCESS) {                                     \
      return error;                                                     \
    }                                                                   \
    lmad_copy_##NAME(ctx, r,                                            \
                     (ELEM_TYPE*)s.host, 0, s.strides,                  \
                     (ELEM_TYPE*)src, src_offset, src_strides, shape);  \
    /* Blocking, as the host buffer is freed below. */                  \
    error = memcpy_host2gpu(ctx, provenance, true,                      \
                            s.gpu, 0, s.host, 0, s.nbytes);             \
    if (error == FUTHARK_SUCCESS) {                                     \
      error = lmad_copy_gpu2gpu_##NAME(ctx, provenance, r,              \
                                       dst, dst_offset, dst_strides,    \
                                       s.gpu, 0, s.strides, shape);     \
    }                                                                   \
    staging_free(ctx, &s);                                              \
    if (error == FUTHARK_SUCCESS && sync) {                             \
      error = futhark_context_sync(ctx);                                \
    }                                                                   \
    return error;                                                       \
  }

#define GEN_LMAD_COPY_GPU2HOST(NAME, ELEM_TYPE)                         \
  static int lmad_copy_gpu2host_##NAME                                  \
  (struct futhark_context* ctx, const char* provenance, bool sync,      \
   int r,                                                               \
   unsigned char* dst, int64_t dst_offset, int64_t dst_strides[r],      \
   gpu_mem src, int64_t src_offset, int64_t src_strides[r],             \
   int64_t shape[r]) {                                                  \
    log_copy(ctx, "GPU to host", provenance, r, dst_offset, dst_strides, \
             src_offset, src_strides, shape);                           \
    int64_t size = sizeof(ELEM_TYPE);                                   \
    for (int i = 0; i < r; i++) { size *= shape[i]; }                   \
    if (size == 0) { return FUTHARK_SUCCESS; }                          \
    if (lmad_memcpyable(r, dst_strides, src_strides, shape)) {          \
      if (ctx->logging) {                                               \
        lock_lock(&ctx->log_lock);                                      \
        fprintf(ctx->log, "## Flat copy\n\n");                          \
        lock_unlock(&ctx->log_lock);                                    \
      }                                                                 \
      return memcpy_gpu2host(ctx, provenance, sync,                     \
                             dst, dst_offset*sizeof(ELEM_TYPE),         \
                             src, src_offset*sizeof(ELEM_TYPE),         \
                             size);                                     \
    }                                                                   \
    if (ctx->logging) {                                                 \
      lock_lock(&ctx->log_lock);                                        \
      fprintf(ctx->log, "## General copy\n\n");                         \
      lock_unlock(&ctx->log_lock);                                      \
    }                                                                   \
    struct staging s;                                                   \
    int error = staging_alloc(ctx, &s, sizeof(ELEM_TYPE), r, shape);    \
    if (error != FUTHARK_SUCCESS) {                                     \
      return error;                                                     \
    }                                                                   \
    error = lmad_copy_gpu2gpu_##NAME(ctx, provenance, r,                \
                                     s.gpu, 0, s.strides,               \
                                     src, src_offset, src_strides,      \
                                     shape);                            \
    if (error == FUTHARK_SUCCESS) {                                     \
      /* Blocking, as the host buffer is read below. */                 \
      error = memcpy_gpu2host(ctx, provenance, true,                    \
                              s.host, 0, s.gpu, 0, s.nbytes);           \
    }                                                                   \
    if (error == FUTHARK_SUCCESS) {                                     \
      lmad_copy_##NAME(ctx, r,                                          \
                       (ELEM_TYPE*)dst, dst_offset, dst_strides,        \
                       (ELEM_TYPE*)s.host, 0, s.strides, shape);        \
    }                                                                   \
    staging_free(ctx, &s);                                              \
    if (error == FUTHARK_SUCCESS && sync) {                             \
      error = futhark_context_sync(ctx);                                \
    }                                                                   \
    return error;                                                       \
  }

GEN_MAP_TRANSPOSE_GPU2GPU(1b, uint8_t)
GEN_MAP_TRANSPOSE_GPU2GPU(2b, uint16_t)
GEN_MAP_TRANSPOSE_GPU2GPU(4b, uint32_t)
GEN_MAP_TRANSPOSE_GPU2GPU(8b, uint64_t)

GEN_LMAD_COPY_ELEMENTS_GPU2GPU(1b, uint8_t)
GEN_LMAD_COPY_ELEMENTS_GPU2GPU(2b, uint16_t)
GEN_LMAD_COPY_ELEMENTS_GPU2GPU(4b, uint32_t)
GEN_LMAD_COPY_ELEMENTS_GPU2GPU(8b, uint64_t)

GEN_LMAD_COPY_GPU2GPU(1b, uint8_t)
GEN_LMAD_COPY_GPU2GPU(2b, uint16_t)
GEN_LMAD_COPY_GPU2GPU(4b, uint32_t)
GEN_LMAD_COPY_GPU2GPU(8b, uint64_t)

GEN_LMAD_COPY_HOST2GPU(1b, uint8_t)
GEN_LMAD_COPY_HOST2GPU(2b, uint16_t)
GEN_LMAD_COPY_HOST2GPU(4b, uint32_t)
GEN_LMAD_COPY_HOST2GPU(8b, uint64_t)

GEN_LMAD_COPY_GPU2HOST(1b, uint8_t)
GEN_LMAD_COPY_GPU2HOST(2b, uint16_t)
GEN_LMAD_COPY_GPU2HOST(4b, uint32_t)
GEN_LMAD_COPY_GPU2HOST(8b, uint64_t)

// End of gpu.h
