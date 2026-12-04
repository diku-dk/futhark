// Beginning par_copy.h.

struct segop_par_memcpy_args {
  struct futhark_context *ctx;
  void *dst;
  void *src;
  size_t size;
};

int segop_par_memcpy_top_parloop(
  void *args,
  int64_t start,
  int64_t end,
  int subtask_id,
  int tid
) {
  struct segop_par_memcpy_args cast_args = *(struct segop_par_memcpy_args*)args;
  struct futhark_context *ctx = cast_args.ctx;
  uint8_t *dst = cast_args.dst;
  uint8_t *src = cast_args.src;
  size_t size = cast_args.size;
  size_t range = (size_t)end - (size_t)start;

  memcpy(dst+start, src+start, range);

  return 0;
}

int segop_par_memcpy_top(
  void *args,
  int64_t iterations,
  int tid,
  struct scheduler_info info
) {
  struct segop_par_memcpy_args cast_args = *(struct segop_par_memcpy_args*)args;
  struct futhark_context *ctx = cast_args.ctx;

  struct scheduler_parloop task = (struct scheduler_parloop) {
    .args = args,
    .fn = segop_par_memcpy_top_parloop,
    .iterations = iterations,
    .info = info,
    .name = "segop_par_memcpy_top_parloop",
  };

  return scheduler_execute_task(&ctx->scheduler, &task);
}

static void par_memcpy(
  struct futhark_context *ctx,
  int64_t *time, int64_t *iter,
  void* dst,
  void* src,
  size_t size
) {
  struct segop_par_memcpy_args task_args = (struct segop_par_memcpy_args) {
    .ctx = ctx,
    .dst = dst,
    .src = src,
    .size = size,
  };

  struct scheduler_segop task = (struct scheduler_segop) {
    .args = &task_args,
    .top_level_fn = segop_par_memcpy_top,
    .nested_fn = NULL,
    .name = "segop_par_memcpy",
    .iterations = size,
    .task_time = time,
    .task_iter = iter,
    .sched = STATIC,
  };

  int task_err = scheduler_prepare_task(
    &ctx->scheduler,
    &task
  );
}

#define GEN_PAR_MAP_TRANSPOSE(NAME, ELEM_TYPE)                       \
struct segop_par_transpose_##NAME##_args {                           \
  struct futhark_context *ctx;                                       \
  int64_t *time;                                                     \
  int64_t *iter;                                                     \
  ELEM_TYPE *dst;                                                    \
  int64_t dst_row_stride;                                            \
  ELEM_TYPE *src;                                                    \
  int64_t src_row_stride;                                            \
  int64_t rb;                                                        \
  int64_t re;                                                        \
  int64_t cb;                                                        \
  int64_t ce;                                                        \
};                                                                   \
                                                                     \
static void par_transpose_##NAME(                                    \
  struct futhark_context *ctx,                                       \
  int64_t *time, int64_t *iter,                                      \
  ELEM_TYPE *dst, int64_t dst_row_stride,                            \
  ELEM_TYPE *src, int64_t src_row_stride,                            \
  int64_t rb, int64_t re, int64_t cb, int64_t ce                     \
);                                                                   \
                                                                     \
int segop_par_transpose_##NAME##_nested_parloop(                     \
  void *args,                                                        \
  int64_t start,                                                     \
  int64_t end,                                                       \
  int subtask_id,                                                    \
  int tid                                                            \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
  int64_t *time = cast_args.time;                                    \
  int64_t *iter = cast_args.iter;                                    \
  ELEM_TYPE *dst = cast_args.dst;                                    \
  int64_t dst_row_stride = cast_args.dst_row_stride;                 \
  ELEM_TYPE *src = cast_args.src;                                    \
  int64_t src_row_stride = cast_args.src_row_stride;                 \
  int64_t rb = cast_args.rb;                                         \
  int64_t re = cast_args.re;                                         \
  int64_t cb = cast_args.cb;                                         \
  int64_t ce = cast_args.ce;                                         \
  int64_t r = re - rb;                                               \
  int64_t c = ce - cb;                                               \
                                                                     \
  for (int64_t i = start; i < end; i++) {                            \
    if (c <= r) {                                                    \
      switch (i) {                                                   \
        case 0:                                                      \
          par_transpose_##NAME(ctx, time, iter,                      \
                           dst, dst_row_stride, src, src_row_stride, \
                           rb, rb + r/2, cb, ce);                    \
          break;                                                     \
                                                                     \
        case 1:                                                      \
          par_transpose_##NAME(ctx, time, iter,                      \
                           dst, dst_row_stride, src, src_row_stride, \
                           rb + r/2, re, cb, ce);                    \
          break;                                                     \
                                                                     \
        default:                                                     \
          return 1;                                                  \
      }                                                              \
    } else {                                                         \
      switch (i) {                                                   \
        case 0:                                                      \
          par_transpose_##NAME(ctx, time, iter,                      \
                           dst, dst_row_stride, src, src_row_stride, \
                           rb, re, cb, cb + c/2);                    \
          break;                                                     \
                                                                     \
        case 1:                                                      \
          par_transpose_##NAME(ctx, time, iter,                      \
                           dst, dst_row_stride, src, src_row_stride, \
                           rb, re, cb + c/2, ce);                    \
          break;                                                     \
                                                                     \
        default:                                                     \
          return 1;                                                  \
      }                                                              \
    }                                                                \
  }                                                                  \
                                                                     \
  return 0;                                                          \
}                                                                    \
                                                                     \
int segop_par_transpose_##NAME##_nested(                             \
  void *args,                                                        \
  int64_t iterations,                                                \
  int tid,                                                           \
  struct scheduler_info info                                         \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
                                                                     \
  struct scheduler_parloop task = (struct scheduler_parloop) {       \
    .args = args,                                                    \
    .fn = segop_par_transpose_##NAME##_nested_parloop,               \
    .iterations = iterations,                                        \
    .info = info,                                                    \
    .name = "segop_par_transpose_##NAME##_parloop",                  \
  };                                                                 \
                                                                     \
  return scheduler_execute_task(&ctx->scheduler, &task);             \
}                                                                    \
                                                                     \
int segop_par_transpose_##NAME##_top_parloop(                        \
  void *args,                                                        \
  int64_t start,                                                     \
  int64_t end,                                                       \
  int subtask_id,                                                    \
  int tid                                                            \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
  int64_t *time = cast_args.time;                                    \
  int64_t *iter = cast_args.iter;                                    \
  ELEM_TYPE *dst = cast_args.dst;                                    \
  int64_t dst_row_stride = cast_args.dst_row_stride;                 \
  ELEM_TYPE *src = cast_args.src;                                    \
  int64_t src_row_stride = cast_args.src_row_stride;                 \
  int64_t rb = cast_args.rb;                                         \
  int64_t re = cast_args.re;                                         \
  int64_t cb = cast_args.cb;                                         \
  int64_t ce = cast_args.ce;                                         \
  int64_t r = re - rb;                                               \
  int64_t c = ce - cb;                                               \
                                                                     \
  for (int64_t i = start; i < end; i++) {                            \
    if (c <= r) {                                                    \
      switch (i) {                                                   \
        case 0:                                                      \
          transpose_##NAME(dst, dst_row_stride, src, src_row_stride, \
                       rb, rb + r/2, cb, ce);                        \
          break;                                                     \
                                                                     \
        case 1:                                                      \
          transpose_##NAME(dst, dst_row_stride, src, src_row_stride, \
                       rb + r/2, re, cb, ce);                        \
          break;                                                     \
                                                                     \
        default:                                                     \
          return 1;                                                  \
      }                                                              \
    } else {                                                         \
      switch (i) {                                                   \
        case 0:                                                      \
          transpose_##NAME(dst, dst_row_stride, src, src_row_stride, \
                       rb, re, cb, cb + c/2);                        \
          break;                                                     \
                                                                     \
        case 1:                                                      \
          transpose_##NAME(dst, dst_row_stride, src, src_row_stride, \
                       rb, re, cb + c/2, ce);                        \
          break;                                                     \
                                                                     \
        default:                                                     \
          return 1;                                                  \
      }                                                              \
    }                                                                \
  }                                                                  \
                                                                     \
  return 0;                                                          \
}                                                                    \
                                                                     \
int segop_par_transpose_##NAME##_top(                                \
  void *args,                                                        \
  int64_t iterations,                                                \
  int tid,                                                           \
  struct scheduler_info info                                         \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
                                                                     \
  struct scheduler_parloop task = (struct scheduler_parloop) {       \
    .args = args,                                                    \
    .fn = segop_par_transpose_##NAME##_top_parloop,                  \
    .iterations = iterations,                                        \
    .info = info,                                                    \
    .name = "segop_par_transpose_##NAME##_top_parloop",              \
  };                                                                 \
                                                                     \
  return scheduler_execute_task(&ctx->scheduler, &task);             \
}                                                                    \
                                                                     \
int segop_par_transpose_##NAME##_top_copying_parloop(                \
  void *args,                                                        \
  int64_t start,                                                     \
  int64_t end,                                                       \
  int subtask_id,                                                    \
  int tid                                                            \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
  int64_t *time = cast_args.time;                                    \
  int64_t *iter = cast_args.iter;                                    \
  ELEM_TYPE *dst = cast_args.dst;                                    \
  int64_t dst_row_stride = cast_args.dst_row_stride;                 \
  ELEM_TYPE *src = cast_args.src;                                    \
  int64_t src_row_stride = cast_args.src_row_stride;                 \
  int64_t rb = cast_args.rb;                                         \
  int64_t re = cast_args.re;                                         \
  int64_t cb = cast_args.cb;                                         \
  int64_t ce = cast_args.ce;                                         \
                                                                     \
  for (int64_t j = start; j < end; j++) {                            \
    for (int64_t i = rb; i < re; i++) {                              \
      dst[(cb + j) * dst_row_stride + i] =                           \
        src[i * src_row_stride + (cb + j)];                          \
    }                                                                \
  }                                                                  \
                                                                     \
  return 0;                                                          \
}                                                                    \
                                                                     \
int segop_par_transpose_##NAME##_copying_top(                        \
  void *args,                                                        \
  int64_t iterations,                                                \
  int tid,                                                           \
  struct scheduler_info info                                         \
) {                                                                  \
  struct segop_par_transpose_##NAME##_args cast_args =               \
    *(struct segop_par_transpose_##NAME##_args*)args;                \
  struct futhark_context *ctx = cast_args.ctx;                       \
                                                                     \
                                                                     \
  struct scheduler_parloop task = (struct scheduler_parloop) {       \
    .args = args,                                                    \
    .fn = segop_par_transpose_##NAME##_top_copying_parloop,          \
    .iterations = iterations,                                        \
    .info = info,                                                    \
    .name = "segop_par_transpose_##NAME##_top_copying_parloop",      \
  };                                                                 \
                                                                     \
  return scheduler_execute_task(&ctx->scheduler, &task);             \
}                                                                    \
                                                                     \
static void par_transpose_##NAME(                                    \
  struct futhark_context *ctx,                                       \
  int64_t *time, int64_t *iter,                                      \
  ELEM_TYPE *dst, int64_t dst_row_stride,                            \
  ELEM_TYPE *src, int64_t src_row_stride,                            \
  int64_t rb, int64_t re, int64_t cb, int64_t ce                     \
) {                                                                  \
  int64_t r = re - rb;                                               \
  int64_t c = ce - cb;                                               \
  struct segop_par_transpose_##NAME##_args task_args =               \
  (struct segop_par_transpose_##NAME##_args) {                       \
    .ctx = ctx,                                                      \
    .time = time,                                                    \
    .iter = iter,                                                    \
    .dst = dst,                                                      \
    .dst_row_stride = dst_row_stride,                                \
    .src = src,                                                      \
    .src_row_stride = src_row_stride,                                \
    .rb = rb,                                                        \
    .re = re,                                                        \
    .cb = cb,                                                        \
    .ce = ce,                                                        \
  };                                                                 \
                                                                     \
  if (r > 512 || c > 256) {                                          \
    struct scheduler_segop task = (struct scheduler_segop) {         \
      .args = &task_args,                                            \
      .top_level_fn = segop_par_transpose_##NAME##_top,              \
      .nested_fn = segop_par_transpose_##NAME##_nested,              \
      .name = "segop_par_transpose_##NAME##",                        \
      .iterations = 2,                                               \
      .task_time = time,                                             \
      .task_iter = iter,                                             \
      .sched = DYNAMIC,                                              \
    };                                                               \
                                                                     \
    int task_err = scheduler_prepare_task(                           \
      &ctx->scheduler,                                               \
      &task                                                          \
    );                                                               \
  } else {                                                           \
    struct scheduler_segop task = (struct scheduler_segop) {         \
      .args = &task_args,                                            \
      .top_level_fn = segop_par_transpose_##NAME##_copying_top,      \
      .nested_fn = NULL,                                             \
      .name = "segop_par_transpose_##NAME##_copying",                \
      .iterations = c,                                               \
      .task_time = time,                                             \
      .task_iter = iter,                                             \
      .sched = DYNAMIC,                                              \
    };                                                               \
                                                                     \
    int task_err = scheduler_prepare_task(                           \
      &ctx->scheduler,                                               \
      &task                                                          \
    );                                                               \
  }                                                                  \
}                                                                    \
struct segop_par_map_transpose_##NAME##_args {                       \
  struct futhark_context *ctx;                                       \
  int64_t *time;                                                     \
  int64_t *iter;                                                     \
  ELEM_TYPE *dst;                                                    \
  ELEM_TYPE *src;                                                    \
  const struct lmad_transpose *tr;                                   \
};                                                                   \
                                                                     \
int segop_par_map_transpose_##NAME##_top_parloop(                    \
  void *args,                                                        \
  int64_t start,                                                     \
  int64_t end,                                                       \
  int subtask_id,                                                    \
  int tid                                                            \
) {                                                                  \
  struct segop_par_map_transpose_##NAME##_args cast_args =           \
    *(struct segop_par_map_transpose_##NAME##_args*)args;            \
  struct futhark_context *ctx = cast_args.ctx;                       \
  ELEM_TYPE *dst = cast_args.dst;                                    \
  ELEM_TYPE *src = cast_args.src;                                    \
  const struct lmad_transpose *tr = cast_args.tr;                    \
                                                                     \
  for (int64_t k = start; k < end; k++) {                            \
    transpose_##NAME(                                                \
      dst + k * tr->dst_array_stride,                                \
      tr->dst_row_stride,                                            \
      src + k * tr->src_array_stride,                                \
      tr->src_row_stride,                                            \
      0, tr->rows, 0, tr->cols                                       \
    );                                                               \
  }                                                                  \
                                                                     \
  return 0;                                                          \
}                                                                    \
                                                                     \
int segop_par_map_transpose_##NAME##_top(                            \
  void *args,                                                        \
  int64_t iterations,                                                \
  int tid,                                                           \
  struct scheduler_info info                                         \
) {                                                                  \
  struct segop_par_map_transpose_##NAME##_args cast_args =           \
    *(struct segop_par_map_transpose_##NAME##_args*)args;            \
  struct futhark_context *ctx = cast_args.ctx;                       \
                                                                     \
  struct scheduler_parloop task = (struct scheduler_parloop) {       \
    .args = args,                                                    \
    .fn = segop_par_map_transpose_##NAME##_top_parloop,              \
    .iterations = iterations,                                        \
    .info = info,                                                    \
    .name = "segop_par_map_transpose_##NAME##_top_parloop",          \
  };                                                                 \
                                                                     \
  return scheduler_execute_task(&ctx->scheduler, &task);             \
}                                                                    \
                                                                     \
int segop_par_map_transpose_##NAME##_nested_parloop(                 \
  void *args,                                                        \
  int64_t start,                                                     \
  int64_t end,                                                       \
  int subtask_id,                                                    \
  int tid                                                            \
) {                                                                  \
  struct segop_par_map_transpose_##NAME##_args cast_args =           \
    *(struct segop_par_map_transpose_##NAME##_args*)args;            \
  struct futhark_context *ctx = cast_args.ctx;                       \
  int64_t *time = cast_args.time;                                    \
  int64_t *iter = cast_args.iter;                                    \
  ELEM_TYPE *dst = cast_args.dst;                                    \
  ELEM_TYPE *src = cast_args.src;                                    \
  const struct lmad_transpose *tr = cast_args.tr;                    \
                                                                     \
  for (int64_t k = start; k < end; k++) {                            \
    par_transpose_##NAME(                                            \
      ctx,                                                           \
      time, iter,                                                    \
      dst + k * tr->dst_array_stride,                                \
      tr->dst_row_stride,                                            \
      src + k * tr->src_array_stride,                                \
      tr->src_row_stride,                                            \
      0, tr->rows, 0, tr->cols                                       \
    );                                                               \
  }                                                                  \
                                                                     \
  return 0;                                                          \
}                                                                    \
                                                                     \
int segop_par_map_transpose_##NAME##_nested(                         \
  void *args,                                                        \
  int64_t iterations,                                                \
  int tid,                                                           \
  struct scheduler_info info                                         \
) {                                                                  \
  struct segop_par_map_transpose_##NAME##_args cast_args =           \
    *(struct segop_par_map_transpose_##NAME##_args*)args;            \
  struct futhark_context *ctx = cast_args.ctx;                       \
                                                                     \
  struct scheduler_parloop task = (struct scheduler_parloop) {       \
    .args = args,                                                    \
    .fn = segop_par_map_transpose_##NAME##_nested_parloop,           \
    .iterations = iterations,                                        \
    .info = info,                                                    \
    .name = "segop_par_map_transpose_##NAME##_nested_parloop",       \
  };                                                                 \
                                                                     \
  return scheduler_execute_task(&ctx->scheduler, &task);             \
}                                                                    \
                                                                     \
static void par_map_transpose_##NAME(                                \
  struct futhark_context *ctx,                                       \
  int64_t *time, int64_t *iter,                                      \
  ELEM_TYPE *dst, ELEM_TYPE *src, const struct lmad_transpose *tr    \
) {                                                                  \
  struct segop_par_map_transpose_##NAME##_args task_args =           \
    (struct segop_par_map_transpose_##NAME##_args) {                 \
      .ctx = ctx,                                                    \
      .time = time,                                                  \
      .iter = iter,                                                  \
      .dst = dst,                                                    \
      .src = src,                                                    \
      .tr = tr,                                                      \
    };                                                               \
                                                                     \
  struct scheduler_segop task = (struct scheduler_segop) {           \
    .args = &task_args,                                              \
    .top_level_fn = segop_par_map_transpose_##NAME##_top,            \
    .nested_fn = segop_par_map_transpose_##NAME##_nested,            \
    .name = "segop_par_map_transpose_##NAME",                        \
    .iterations = tr->num_arrays,                                    \
    .task_time = time,                                               \
    .task_iter = iter,                                               \
    .sched = DYNAMIC,                                                \
  };                                                                 \
                                                                     \
  int task_err = scheduler_prepare_task(                             \
    &ctx->scheduler,                                                 \
    &task                                                            \
  );                                                                 \
}                                                                    \

GEN_PAR_MAP_TRANSPOSE(1b, uint8_t)
GEN_PAR_MAP_TRANSPOSE(2b, uint16_t)
GEN_PAR_MAP_TRANSPOSE(4b, uint32_t)
GEN_PAR_MAP_TRANSPOSE(8b, uint64_t)
                      
#define GEN_PAR_LMAD_COPY_ELEMENTS(NAME, ELEM_TYPE)             \
struct segop_par_lmad_copy_elements_##NAME##_args {             \
  struct futhark_context *ctx;                                  \
  int64_t *time;                                                \
  int64_t *iter;                                                \
  int r;                                                        \
  ELEM_TYPE *dst;                                               \
  int64_t *dst_strides;                                         \
  ELEM_TYPE *src;                                               \
  int64_t *src_strides;                                         \
  int64_t *shape;                                               \
};                                                              \
                                                                \
static void par_lmad_copy_elements_##NAME(                      \
  struct futhark_context *ctx,                                  \
  int64_t *time, int64_t *iter,                                 \
  int r,                                                        \
  ELEM_TYPE *dst, int64_t dst_strides[r],                       \
  ELEM_TYPE *src, int64_t src_strides[r],                       \
  int64_t shape[r]                                              \
);                                                              \
                                                                \
int segop_lmad_copy_elements_##NAME##_nested_parloop(           \
  void *args,                                                   \
  int64_t start,                                                \
  int64_t end,                                                  \
  int subtask_id,                                               \
  int tid                                                       \
) {                                                             \
  struct segop_par_lmad_copy_elements_##NAME##_args cast_args = \
    *(struct segop_par_lmad_copy_elements_##NAME##_args*)args;  \
  struct futhark_context *ctx = cast_args.ctx;                  \
  int64_t *time = cast_args.time;                               \
  int64_t *iter = cast_args.iter;                               \
  int r = cast_args.r;                                          \
  ELEM_TYPE *dst = cast_args.dst;                               \
  int64_t *dst_strides = cast_args.dst_strides;                 \
  ELEM_TYPE *src = cast_args.src;                               \
  int64_t *src_strides = cast_args.src_strides;                 \
  int64_t *shape = cast_args.shape;                             \
                                                                \
  if (r == 1) {                                                 \
    for (int64_t i = start; i < end; i++) {                     \
      dst[i*dst_strides[0]] = src[i*src_strides[0]];            \
    }                                                           \
  } else if (r > 1) {                                           \
    for (int64_t i = start; i < end; i++) {                     \
      par_lmad_copy_elements_##NAME(                            \
        ctx,                                                    \
        time, iter,                                             \
        r-1,                                                    \
        dst+i*dst_strides[0], dst_strides+1,                    \
        src+i*src_strides[0], src_strides+1,                    \
        shape+1                                                 \
      );                                                        \
    }                                                           \
  }                                                             \
                                                                \
  return 0;                                                     \
}                                                               \
                                                                \
int segop_par_lmad_copy_elements_##NAME##_nested(               \
  void *args,                                                   \
  int64_t iterations,                                           \
  int tid,                                                      \
  struct scheduler_info info                                    \
) {                                                             \
  struct segop_par_lmad_copy_elements_##NAME##_args cast_args = \
    *(struct segop_par_lmad_copy_elements_##NAME##_args*)args;  \
  struct futhark_context *ctx = cast_args.ctx;                  \
                                                                \
  struct scheduler_parloop task = (struct scheduler_parloop) {  \
    .args = args,                                               \
    .fn = segop_lmad_copy_elements_##NAME##_nested_parloop,     \
    .iterations = iterations,                                   \
    .info = info,                                               \
    .name = "segop_lmad_copy_elements_##NAME##_nested_parloop", \
  };                                                            \
                                                                \
  return scheduler_execute_task(&ctx->scheduler, &task);        \
}                                                               \
                                                                \
int segop_lmad_copy_elements_##NAME##_top_parloop(              \
  void *args,                                                   \
  int64_t start,                                                \
  int64_t end,                                                  \
  int subtask_id,                                               \
  int tid                                                       \
) {                                                             \
  struct segop_par_lmad_copy_elements_##NAME##_args cast_args = \
    *(struct segop_par_lmad_copy_elements_##NAME##_args*)args;  \
  struct futhark_context *ctx = cast_args.ctx;                  \
  int r = cast_args.r;                                          \
  ELEM_TYPE *dst = cast_args.dst;                               \
  int64_t *dst_strides = cast_args.dst_strides;                 \
  ELEM_TYPE *src = cast_args.src;                               \
  int64_t *src_strides = cast_args.src_strides;                 \
  int64_t *shape = cast_args.shape;                             \
                                                                \
  if (r == 1) {                                                 \
    for (int64_t i = start; i < end; i++) {                     \
      dst[i*dst_strides[0]] = src[i*src_strides[0]];            \
    }                                                           \
  } else if (r > 1) {                                           \
    for (int64_t i = start; i < end; i++) {                     \
      lmad_copy_elements_##NAME(                                \
        r-1,                                                    \
        dst+i*dst_strides[0], dst_strides+1,                    \
        src+i*src_strides[0], src_strides+1,                    \
        shape+1                                                 \
      );                                                        \
    }                                                           \
  }                                                             \
                                                                \
  return 0;                                                     \
}                                                               \
                                                                \
int segop_par_lmad_copy_elements_##NAME##_top(                  \
  void *args,                                                   \
  int64_t iterations,                                           \
  int tid,                                                      \
  struct scheduler_info info                                    \
) {                                                             \
  struct segop_par_lmad_copy_elements_##NAME##_args cast_args = \
    *(struct segop_par_lmad_copy_elements_##NAME##_args*)args;  \
  struct futhark_context *ctx = cast_args.ctx;                  \
                                                                \
  struct scheduler_parloop task = (struct scheduler_parloop) {  \
    .args = args,                                               \
    .fn = segop_lmad_copy_elements_##NAME##_top_parloop,        \
    .iterations = iterations,                                   \
    .info = info,                                               \
    .name = "segop_lmad_copy_elements_##NAME##_top_parloop",    \
  };                                                            \
                                                                \
  return scheduler_execute_task(&ctx->scheduler, &task);        \
}                                                               \
                                                                \
static void par_lmad_copy_elements_##NAME(                      \
  struct futhark_context *ctx,                                  \
  int64_t *time, int64_t *iter,                                 \
  int r,                                                        \
  ELEM_TYPE *dst, int64_t dst_strides[r],                       \
  ELEM_TYPE *src, int64_t src_strides[r],                       \
  int64_t shape[r]                                              \
) {                                                             \
  struct segop_par_lmad_copy_elements_##NAME##_args task_args = \
    (struct segop_par_lmad_copy_elements_##NAME##_args) {       \
      .ctx = ctx,                                               \
      .time = time,                                             \
      .iter = iter,                                             \
      .r = r,                                                   \
      .dst = dst,                                               \
      .dst_strides = dst_strides,                               \
      .src = src,                                               \
      .src_strides = src_strides,                               \
      .shape = shape,                                           \
    };                                                          \
                                                                \
  struct scheduler_segop task = (struct scheduler_segop) {      \
    .args = &task_args,                                         \
    .top_level_fn = segop_par_lmad_copy_elements_##NAME##_top,  \
    .nested_fn = segop_par_lmad_copy_elements_##NAME##_nested,  \
    .name = "segop_par_lmad_copy_elements_##NAME",              \
    .iterations = shape[0],                                     \
    .task_time = time,                                          \
    .task_iter = iter,                                          \
    .sched = DYNAMIC,                                           \
  };                                                            \
                                                                \
  int task_err = scheduler_prepare_task(                        \
    &ctx->scheduler,                                            \
    &task                                                       \
  );                                                            \
}                                                               \

GEN_PAR_LMAD_COPY_ELEMENTS(1b, uint8_t)
GEN_PAR_LMAD_COPY_ELEMENTS(2b, uint16_t)
GEN_PAR_LMAD_COPY_ELEMENTS(4b, uint32_t)
GEN_PAR_LMAD_COPY_ELEMENTS(8b, uint64_t)

#define GEN_PAR_LMAD_COPY(NAME, ELEM_TYPE)                          \
static void par_lmad_copy_##NAME(                                   \
  struct futhark_context *ctx,                                      \
  int64_t *time, int64_t *iter,                                     \
  int r,                                                            \
  ELEM_TYPE *dst, int64_t dst_offset, int64_t dst_strides[r],       \
  ELEM_TYPE *src, int64_t src_offset, int64_t src_strides[r],       \
  int64_t shape[r]                                                  \
) {                                                                 \
  log_copy(                                                         \
    ctx,                                                            \
    "CPU to CPU",                                                   \
    NULL,                                                           \
    r,                                                              \
    dst_offset,                                                     \
    dst_strides,                                                    \
    src_offset,                                                     \
    src_strides,                                                    \
    shape                                                           \
  );                                                                \
                                                                    \
  int64_t size = 1;                                                 \
  for (int i = 0; i < r; i++) { size *= shape[i]; }                 \
  if (size == 0) { return; }                                        \
                                                                    \
  if (ctx->logging) fprintf(ctx->log, "## (Parallel)\n");           \
                                                                    \
  struct lmad_transpose tr;                                         \
  if (lmad_map_tr(&tr, r, dst_strides, src_strides, shape)) {       \
    log_transpose(ctx, &tr);                                        \
    par_map_transpose_##NAME(                                       \
      ctx,                                                          \
      time, iter,                                                   \
      dst+dst_offset,                                               \
      src+src_offset,                                               \
      &tr                                                           \
    );                                                              \
  } else if (lmad_memcpyable(r, dst_strides, src_strides, shape)) { \
    if (ctx->logging) fprintf(ctx->log, "## Flat copy\n\n");        \
    par_memcpy(                                                     \
      ctx,                                                          \
      time, iter,                                                   \
      dst+dst_offset,                                               \
      src+src_offset,                                               \
      size*sizeof(*dst)                                             \
    );                                                              \
  } else {                                                          \
    if (ctx->logging) fprintf(ctx->log, "## General copy\n\n");     \
    par_lmad_copy_elements_##NAME(                                  \
      ctx,                                                          \
      time, iter,                                                   \
      r,                                                            \
      dst+dst_offset, dst_strides,                                  \
      src+src_offset, src_strides, shape                            \
    );                                                              \
  }                                                                 \
}                                                                   \

GEN_PAR_LMAD_COPY(1b, uint8_t)
GEN_PAR_LMAD_COPY(2b, uint16_t)
GEN_PAR_LMAD_COPY(4b, uint32_t)
GEN_PAR_LMAD_COPY(8b, uint64_t)

// End of par_copy.h.
