.. _c-api:

C API Reference
===============

A Futhark program ``futlib.fut`` compiled to a C library with the ``--library``
command line option produces three files: ``futlib.c``, ``futlib.h``, and
``futlib.json``. The API provided in the ``.h`` file is documented in the
following.

The ``.h`` file can be included by a C++ source file to access the
functions (``extern "C"`` is added automatically), but the ``.c`` file
must be compiled with a proper C compiler and the resulting object
file linked with the rest of the program.

Using the API requires creating a *configuration object*, which is
then used to obtain a *context object*, which is then used to perform
most other operations, such as calling Futhark functions.

Most functions that can fail return an integer: 0 on success and a
non-zero value on error, as documented below.  Others return a
``NULL`` pointer.  Use :c:func:`futhark_context_get_error` to get a
(possibly) more precise error message.

Some functions take a C string (``const char*``) as argument.  Unless
otherwise indicated, the string will be copied if necessary, meaning
the argument string can always be modified (or freed) after the
function returns.

.. c:macro:: FUTHARK_BACKEND_foo

   A preprocessor macro identifying that the backend *foo* was used to
   generate the code; e.g. ``c``, ``opencl``, or ``cuda``.  This can
   be used for conditional compilation of code that only works with
   specific backends.

Error codes
-----------

Most errors result in a not otherwise specified nonzero return
code, but a few classes of errors have distinct error codes.

.. c:macro:: FUTHARK_SUCCESS

   Defined as ``0``.  Returned in case of success.

.. c:macro:: FUTHARK_PROGRAM_ERROR

   Defined as ``2``.  Returned when the program fails due to
   out-of-bounds, an invalid size coercion, invalid entry point
   arguments, or similar misuse.

.. c:macro:: FUTHARK_OUT_OF_MEMORY

   Defined as ``3``.  Returned when the program fails to allocate
   memory.  This is (somewhat) reliable only for GPU memory - due to
   overcommit and other VM tricks, you should not expect running out
   of main memory to be reported gracefully.

Configuration
-------------

Context creation is parameterised by a configuration object.  Any
changes to the configuration must be made *before* calling
:c:func:`futhark_context_new`.  A configuration object must not be
freed before any context objects for which it is used.  The same
configuration must *not* be used for multiple concurrent contexts.
Configuration objects are cheap to create and destroy.

.. c:struct:: futhark_context_config

   An opaque struct representing a Futhark configuration.

.. c:function:: struct futhark_context_config *futhark_context_config_new(void)

   Produce a new configuration object.  You must call
   :c:func:`futhark_context_config_free` when you are done with
   it.

.. c:function:: void futhark_context_config_free(struct futhark_context_config *cfg)

   Free the configuration object.

.. c:function:: void futhark_context_config_set_debugging(struct futhark_context_config *cfg, int flag)

   With a nonzero flag, enable various debugging information, with the
   details specific to the backend.  This may involve spewing copious
   amounts of information to the standard error stream.  It is also
   likely to make the program run much slower.

.. c:function:: void futhark_context_config_set_profiling(struct futhark_context_config *cfg, int flag)

   With a nonzero flag, enable the capture of profiling information.
   This should not significantly impact program performance.  Use
   :c:func:`futhark_context_report` to retrieve captured information,
   the details of which are backend-specific.

.. c:function:: void futhark_context_config_set_logging(struct futhark_context_config *cfg, int flag)

   With a nonzero flag, print a running log to standard error of what
   the program is doing.

.. c:function:: int futhark_context_config_set_tuning_param(struct futhark_context_config *cfg, const char *param_name, size_t new_value)

   Set the value of a tuning parameter.  Returns zero on success, and
   non-zero if the parameter cannot be set.  This is usually because a
   parameter of the given name does not exist.  See
   :c:func:`futhark_get_tuning_param_count` and
   :c:func:`futhark_get_tuning_param_name` for how to query which
   parameters are available.  Most of the tuning parameters are
   applied only when the context is created, but some may be changed
   even after the context is active.  At the moment, only parameters
   of class "threshold" may change after the context has been created.
   Use :c:func:`futhark_get_tuning_param_class` to determine the class
   of a tuning parameter.

.. c:function:: int futhark_get_tuning_param_count(void)

   Return the number of available tuning parameters.  Useful for
   knowing how to call :c:func:`futhark_get_tuning_param_name` and
   :c:func:`futhark_get_tuning_param_class`.

.. c:function:: const char* futhark_get_tuning_param_name(int i)

   Return the name of tuning parameter *i*, counting from zero.

.. c:function:: const char* futhark_get_tuning_param_class(int i)

   Return the class of tuning parameter *i*, counting from zero.

.. c:function:: void futhark_context_config_set_cache_file(struct futhark_context_config *cfg, const char *fname)

   Ask the Futhark context to use a file with the designated file as a
   cross-execution cache.  This can result in faster initialisation of
   the program next time it is run.  For example, the GPU backends
   will store JIT-compiled GPU code in this file.

   The cache is managed entirely automatically, and if it is invalid
   or stale, the program performs initialisation from scratch.  There
   is no machine-readable way to get information about whether the
   cache was hit successfully, but you can enable logging to see what
   happens.

   Pass ``NULL`` to disable caching (this is the default).

Context
-------

.. c:struct:: futhark_context

   An opaque struct representing a Futhark context.

.. c:function:: struct futhark_context *futhark_context_new(struct futhark_context_config *cfg)

   Create a new context object.  You must call
   :c:func:`futhark_context_free` when you are done with it.  It is
   fine for multiple contexts to co-exist within the same process, but
   you must not pass values between them.  They have the same C type,
   so this is an easy mistake to make.

   After you have created a context object, you must immediately call
   :c:func:`futhark_context_get_error`, which will return non-``NULL``
   if initialisation failed.  If initialisation has failed, then you
   still need to call :c:func:`futhark_context_free` to release
   resources used for the context object, but you must not use the
   context object for anything else.

.. c:function:: void futhark_context_free(struct futhark_context *ctx)

   Free the context object.  It must not be used again.  You must call
   :c:func:`futhark_context_sync` before calling this function to
   ensure there are no outstanding asynchronous operations still
   running. The configuration must be freed separately with
   :c:func:`futhark_context_config_free`.

.. c:function:: int futhark_context_sync(struct futhark_context *ctx)

   Block until all outstanding operations, including copies, have
   finished executing.  Many API functions are asynchronous on their
   own.

.. c:function:: void futhark_context_pause_profiling(struct futhark_context *ctx)

   Temporarily suspend the collection of profiling information.  Has
   no effect if profiling was not enabled in the configuration.

.. c:function:: void futhark_context_unpause_profiling(struct futhark_context *ctx)

   Resume the collection of profiling information.  Has no effect if
   profiling was not enabled in the configuration.

.. c:function:: char *futhark_context_get_error(struct futhark_context *ctx)

   A human-readable string describing the last error.  Returns
   ``NULL`` if no error has occurred.  It is the caller's
   responsibility to ``free()`` the returned string.  Any subsequent
   call to the function returns ``NULL``, until a new error occurs.

.. c:function:: void futhark_context_set_logging_file(struct futhark_context *ctx, FILE* f)

   Set the stream used to print diagnostics, debug prints, and logging
   messages during runtime.  This is ``stderr`` by default.  Even when
   this is used to re-route logging messages, fatal errors will still
   only be printed to ``stderr``.

.. c:function:: char *futhark_context_report(struct futhark_context *ctx)

   Produce a C string encoding a JSON object with debug and profiling
   information collected during program runtime. It is the caller's
   responsibility to free the returned string. The format of the string is
   intentionally undocumented and is not a stable format, but can be passed to
   ``futhark profile`` to produce human-readable information. The report is
   likely to only contain interesting information if
   :c:func:`futhark_context_config_set_debugging` or
   :c:func:`futhark_context_config_set_profiling` has been called previously.
   Returns ``NULL`` on failure.

.. c:function:: int futhark_context_clear_caches(struct futhark_context *ctx)

   Release any context-internal caches and buffers that may otherwise
   use computer resources.  This is useful for freeing up those
   resources when no Futhark entry points are expected to run for some
   time.  Particularly relevant when using a GPU backend, due to the
   relative scarcity of GPU memory.

Values
------

Primitive types (``i32``, ``bool``, etc) are mapped directly to their
corresponding C type.  The ``f16`` type is mapped to ``uint16_t``,
because C does not have a standard ``half`` type.  This integer
contains the bitwise representation of the ``f16`` value in the IEEE
754 binary16 format.

.. _array-values:

Arrays of Primitive Values
~~~~~~~~~~~~~~~~~~~~~~~~~~

For each distinct array type of primitives (ignoring sizes), an opaque
C struct is defined.  Arrays of ``f16`` are presented as containing
``uint16_t`` elements.  For types that do not map cleanly to C,
including records, sum types, and arrays of tuples, see
:ref:`opaques`.

All array values share a similar API, which is illustrated here for
the case of the type ``[]i32``.  The creation/retrieval functions are
all asynchronous, so make sure to call :c:func:`futhark_context_sync`
when appropriate.  Memory management is entirely manual.  All values
that are created with a ``new`` function, or returned from an entry
point, *must* at some point be freed manually.  Values are internally
reference counted, so even for entry points that return their input
unchanged, you must still free both the input and the output - this
will not result in a double free.

.. c:struct:: futhark_i32_1d

   An opaque struct representing a Futhark value of type ``[]i32``.

.. c:function:: struct futhark_i32_1d *futhark_new_i32_1d(struct futhark_context *ctx, int32_t *data, int64_t dim0)

   Asynchronously create a new array based on the given data.  The
   dimensions express the number of elements.  The data is copied into
   the new value.  It is the caller's responsibility to eventually
   call :c:func:`futhark_free_i32_1d`.  Multi-dimensional arrays are
   assumed to be in row-major form.  Returns ``NULL`` on failure.

.. c:function:: struct futhark_i32_1d *futhark_new_raw_i32_1d(struct futhark_context *ctx, char *data, int64_t dim0)

   Create an array based on *raw* data, which is used for the
   representation of the array. The ``data`` pointer must remain valid
   for the lifetime of the array and will not be freed by Futhark.
   Returns ``NULL`` on failure. The type of the ``data`` argument
   depends on the backend, and is for example ``cl_mem`` when using
   the OpenCL backend.

   **This is an experimental and unstable interface.**

.. c:function:: int futhark_free_i32_1d(struct futhark_context *ctx, struct futhark_i32_1d *arr)

   Free the value.  In practice, this merely decrements the reference
   count by one.  The value (or at least this reference) must not be
   used again after this function returns.

.. c:function:: int futhark_values_i32_1d(struct futhark_context *ctx, struct futhark_i32_1d *arr, int32_t *data)

   Asynchronously copy data from the value into ``data``, which must
   point to free memory, allocated by the caller, with sufficient
   space to store the full array.  Multi-dimensional arrays are
   written in row-major form.

.. c:function:: int futhark_index_i32_1d(struct futhark_context *ctx, int32_t *out, struct futhark_i32_1d *arr, int64_t i0);

   Asynchronously copy a single element from the array and store it in
   ``*out``. Returns a nonzero value if the index is out of bounds.
   **Note:** if you need to read many elements, it is much faster to
   retrieve the entire array with the ``values`` function,
   particularly when using a GPU backend.

.. c:function:: int futhark_set_i32_1d(struct futhark_context *ctx, struct futhark_i32_1d *arr, int32_t v, int64_t i0);

   Update a single element in the array. Returns a nonzero value if the index is
   out of bounds or data movement fails for other reasons. **Note:** if you want
   to write many elements, it is much faster to retrieve the entire array with
   the ``values`` function, update it using normal code, then construct a new
   array.

   **Warning:** this operation mutates the underlying memory, which means it
   will also affect other arrays aliasing it, possibly including asynchronously
   running code.

.. c:function:: const int64_t *futhark_shape_i32_1d(struct futhark_context *ctx, struct futhark_i32_1d *arr)

   Return a pointer to the shape of the array, with one element per
   dimension.  The lifetime of the shape is the same as ``arr``, and
   must *not* be manually freed.  Assuming ``arr`` is a valid
   object, this function cannot fail.

.. c:function:: char* futhark_values_raw_i32_1d(struct futhark_context *ctx, struct futhark_i32_1d *arr)

   Return a pointer to the underlying storage of the array. The return
   type depends on the backend, and is for example ``cl_mem`` when
   using the OpenCL backend, and an ``id<MTLBuffer>`` cast to ``void*``
   when using the Metal backend. If using unified memory with the
   ``hip`` or ``cuda`` backends, the pointer can be accessed directly
   from CPU code.

   **This is an experimental and unstable interface.**

.. _opaques:

Opaque Values
~~~~~~~~~~~~~

Each instance of a complex type in an entry point (records, nested
tuples, etc) is represented by an opaque C struct named
``futhark_opaque_foo``.  In the general case, ``foo`` will be a hash
of the internal representation.  However, if you insert an explicit
type annotation in the entry point (and the type name contains only
characters valid in C identifiers), that name will be used.  Note that
arrays contain brackets, which are not valid in identifiers.  Defining
a type abbreviation is the best way around this.

The API for opaque values is similar to that of arrays, and the same
rules for memory management apply. You cannot construct them from
scratch (unless they correspond to records or tuples, see
:ref:`records`), but must obtain them via entry points (or
deserialisation, see :c:func:`futhark_restore_opaque_foo`).

.. c:struct:: futhark_opaque_foo

   An opaque struct representing a Futhark value of type ``foo``.

.. c:function:: int futhark_free_opaque_foo(struct futhark_context *ctx, struct futhark_opaque_foo *obj)

   Free the value.  In practice, this merely decrements the reference
   count by one.  The value (or at least this reference) must not be
   used again after this function returns.

.. c:function:: int futhark_store_opaque_foo(struct futhark_context *ctx, const struct futhark_opaque_foo *obj, void **p, size_t *n)

   Serialise an opaque value to a byte sequence, which can later be
   restored with :c:func:`futhark_restore_opaque_foo`.  The byte
   representation is not otherwise specified, and is not stable
   between compiler versions or programs.  It is stable under change
   of compiler backend, but not change of compiler version, or
   modification to the source program (although in most cases the
   format will not change).

   The variable pointed to by ``n`` will always be set to the number
   of bytes needed to represent the value.  The ``p`` parameter is
   more complex:

   * If ``p`` is ``NULL``, the function will write to ``*n``, but not
     actually serialise the opaque value.

   * If ``*p`` is ``NULL``, the function will allocate sufficient
     storage with ``malloc()``, serialise the value, and write the
     address of the byte representation to ``*p``.  The caller gains
     ownership of this allocation and is responsible for freeing it.

   * Otherwise, the serialised representation of the value will be
     stored at ``*p``, which *must* have room for at least ``*n``
     bytes.  This is done asynchronously.

   Returns 0 on success.

.. c:function:: struct futhark_opaque_foo* futhark_restore_opaque_foo(struct futhark_context *ctx, const void *p)

   Asynchronously restore a byte sequence previously written with
   :c:func:`futhark_store_opaque_foo`. Returns ``NULL`` on failure. The byte
   sequence does not need to have been generated by the same program *instance*,
   but it *must* have been generated by the same Futhark program, and compiled
   with the same version of the Futhark compiler. This also implies that this
   function is not safe to call with untrusted input.

.. _records:

Records
~~~~~~~

A record is an opaque type (see above) that supports additional
functions to *project* individual fields (read their values) and to
construct a value given values for the fields. An opaque type is a
record if its definition is a record at the Futhark level. Note that a
tuple is simply a record with numeric fields.

The projection and construction functions are equivalent in
functionality to writing entry points by hand, and so serve only to
cut down on boilerplate. Important things to be aware of:

1. The objects constructed though these functions have their own
   lifetime (like any objects returned from an entry point) and must
   be manually freed, independently of the records from which they are
   projected, or the fields they are constructed from.

2. The objects are however in an *aliasing* relationship with the fields or
   original record. This means you must be careful when passing them to entry
   points that consume their arguments. As always, you don't have to worry about
   this if you never write entry points that consume their arguments, or use the
   ``set`` functions on arrays.

3. You must synchronise before using any scalar results.

The precise functions generated depend on the fields of the record.
The following functions assume a record with Futhark-level type ``type
t = {foo: t1, bar: t2}`` where ``t1`` and ``t2`` are also opaque
types.

.. c:struct:: futhark_opaque_t

   An opaque struct representing a Futhark value of type ``t``.

.. c:struct:: futhark_opaque_t1

   An opaque struct representing a Futhark value of type ``t1``.

.. c:struct:: futhark_opaque_t2

   An opaque struct representing a Futhark value of type ``t2``.

.. c:function:: int futhark_new_opaque_t(struct futhark_context *ctx, struct futhark_opaque_t **out, const struct futhark_opaque_t2 *bar, const struct futhark_opaque_t1 *foo);

   Construct a record in ``*out`` which has the given values for the
   ``bar`` and ``foo`` fields. The parameters are the fields in
   alphabetic order. As a special case, if the record is a tuple
   (i.e., has numeric fields), the parameters are ordered numerically.
   Tuple fields are named ``vX`` where ``X`` is an integer. The
   resulting record *aliases* the values provided for ``bar`` and
   ``foo``, but has its own lifetime, and all values must be
   individually freed when they are no longer needed.

.. c:function:: int futhark_project_opaque_t_bar(struct futhark_context *ctx, struct futhark_opaque_t2 **out, const struct futhark_opaque_t *obj);

   Extract the value of the field ``bar`` from the provided record.
   The resulting value *aliases* the record, but has its own lifetime,
   and must eventually be freed.

.. c:function:: int futhark_project_opaque_t_foo(struct futhark_context *ctx, struct futhark_opaque_t1 **out, const struct futhark_opaque_t *obj);

   Extract the value of the field ``foo`` from the provided record.
   The resulting value *aliases* the record, but has its own lifetime,
   and must eventually be freed.

.. _sums:

Sums
~~~~

A sum type is an opaque type (see above) that supports construction
and destruction functions. An opaque type is a sum type if its
definition is a sum type at the Futhark level.

Similarly to records (see :ref:`Records`), this functionality is
equivalent to writing entry points by hand, and have the same
properties regarding lifetimes.

A sum type consists of one or more variants. A value of this type is
always an instance of one of these variants. In the C API, these
variants are numbered from zero. The numbering is given by the order
in which they are represented in the manifest (see :ref:`manifest`),
which is also the order in which their associated functions are
defined in the header file.

For an opaque sum type ``t``, the following function is always
generated.

.. c:function:: int futhark_variant_opaque_t(struct futhark_context *ctx, const struct futhark_opaque_t *v);

   Return the identifying number of the variant of which this sum type
   is an instance (see above). Cannot fail.

For each variant ``foo``, construction and destruction functions are
defined. The following assume ``t`` is defined as ``type~ t = #foo
([]i32) bool``.

.. c:function:: int futhark_new_opaque_t_foo(struct futhark_context *ctx, struct futhark_opaque_t **out, const struct futhark_i32_1d *v0, const bool v1);

   Construct a value of type ``t`` that is an instance of the variant
   ``foo``. Arguments are provided in the same order as in the
   Futhark-level ``foo`` constructor.

   **Beware:** if ``t`` has size parameters that are only used for
   *other* variants than the one that is being instantiated, those
   size parameters will be set to 0. If this is a problem for your
   application, define your own entry point for constructing a value
   with the proper sizes.

.. c:function:: int futhark_destruct_opaque_t_foo(struct futhark_context *ctx, struct futhark_i32_1d **v0, bool *v1, const struct futhark_opaque_t *obj);

   Extract the payload of variant ``foo`` from the sum value. Despite
   the name, "destruction" does not free the sum type value. The
   extracted values alias the sum value, but has their own lifetime,
   and must eventually be freed.

   **Precondition:** ``t`` must be an instance of the ``foo`` variant,
   which can be determined with :c:func:`futhark_variant_opaque_t`.

.. _arrays_of_opaques:

Arrays of Non-Primitive Values
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

An array that contains a non-primitive type is considered an opaque
value. However, it also supports a subset of the API documented in
:ref:`array-values`.

For an opaque array type ``[]t``, the following functions are always
generated (assuming the generated C type is ``arr1d_t``):

.. c:struct:: futhark_opaque_arr1d_t

   An opaque struct representing a Futhark value of type ``[]t``.

.. c:function:: int futhark_index_opaque_arr1d_t(struct futhark_context *ctx, struct futhark_opaque_t **out, struct futhark_opaque_arr1d_t *arr, int64_t i0);

   Asynchronously copy a single element from the array and store it in
   ``*out``. Returns a nonzero value if the index is out of bounds.

.. c:function:: int futhark_set_opaque_arr1d_t(struct futhark_context *ctx, struct futhark_opaque_arr1d_t *arr, struct futhark_opaque_t *elem, int64_t i0);

   Copy the provided element into the given index in the array. Returns a
   nonzero value if the index is out of bounds or the element has the wrong
   shape.

   **Warning:** this operation mutates the underlying memory, which means it
   will also affect other arrays aliasing it, possibly including asynchronously
   running code.

.. c:function:: const int64_t *futhark_shape_opaque_arr1d_t(struct futhark_context *ctx, struct futhark_opaque_arr1d_t *arr);

   Return a pointer to the shape of the array, with one element per
   dimension. The lifetime of the shape is the same as ``arr``, and
   must *not* be manually freed. Assuming ``arr`` is a valid object,
   this function cannot fail.

.. c:function:: int futhark_new_opaque_arr1d_t(struct futhark_context *ctx, struct futhark_opaque_arr1d_t **out, struct futhark_opaque_t **elems, int64_t dim0);

   Construct a new opaque array comprising the elements passed in the C array
   ``elems``, whose length must be at least the product of the shape. The
   ``elems`` array is interpreted in row-major order to assemble
   multidimensional arrays. The elements must have the same shape. Returns a
   nonzero value if the elements are invalid or something else goes wrong.

   **Note:** This is an expensive operation as the elements are copied
   sequentially to the new array. You should not use this to frequently
   construct large arrays.

   **Note:** You can use this function to construct empty arrays, but in that
   case the inner dimensions of the element types will be considered zero, which
   may violate type invariants, making it impossible to pass these arrays to
   entry points.

Additionally, if the element type is a record (or equivalently a
tuple), for example if the array type is ``[](f32,f32)``, the
following functions are also available:

.. c:struct:: futhark_opaque_arr1d_tup2_f32_f32

   An opaque struct representing a Futhark value of type ``[](f32,f32)``.

.. c:struct:: futhark_f32_1d

   An opaque struct representing a Futhark value of type ``[]f32``.

.. c:function:: int futhark_zip_opaque_arr1d_tup2_f32_f32(struct futhark_context *ctx, struct futhark_opaque_arr1d_tup2_f32_f32 **out, const struct futhark_f32_1d *f_0, const struct futhark_f32_1d *f_1);

   Construct an array of records from arrays of the component values.
   This is analogous to ``zip`` in the source language. The provided
   arrays must have compatible shapes, and the function returns
   nonzero if they do not.

   **Note:** This is a cheap operation, as it does not copy array
   elements.

   **Note:** The resulting array aliases the original arrays.

.. c:function:: int futhark_project_opaque_arr1d_tup2_f32_f32_0(struct futhark_context *ctx, struct futhark_f32_1d **out, const struct futhark_opaque_arr1d_tup2_f32_f32 *obj);

   Retrieve an array of all the ``.0`` fields of the array elements. A
   similar function is provided for each field.

   **Note:** This is a cheap operation, as it does not copy array
   elements.

   **Note:** The resulting array aliases the original array.

Entry points
------------

Entry points are mapped 1:1 to C functions. The return value is stored in an
*out*-parameter.

For example, this Futhark entry point::

  entry sum = i32.sum

Results in the following C function:

.. c:function:: int futhark_entry_sum(struct futhark_context *ctx, int32_t *out0, const struct futhark_i32_1d *in0)

   Asynchronously call the entry point with the given arguments.  Make
   sure to call :c:func:`futhark_context_sync` before using the value
   of ``out0``.

Errors are indicated by a nonzero return value.  On error, the
*out*-parameter is not touched.

The precise semantics of the return value depends on the backend.  For
the sequential C backend, errors will always be available when the
entry point returns, and :c:func:`futhark_context_sync` will always
return zero.  When using a GPU backend such as ``cuda`` or ``opencl``,
the entry point may still be running asynchronous operations when it
returns, in which case the entry point may return zero successfully,
even though execution has already (or will) fail.  These problems will
be reported when :c:func:`futhark_context_sync` is called.  Therefore,
be careful to check the return code of *both* the entry point itself,
and :c:func:`futhark_context_sync`.

For the rules on entry points that consume their input, see
:ref:`api-consumption`.  Note that even if a value has been consumed,
you must still manually free it.  This is the only operation that is
permitted on a consumed value.

GPU
---

The following API functions are available when using the ``opencl``,
``cuda``, ``hip``, or ``metal`` backends.

.. c:function:: void futhark_context_config_set_device(struct futhark_context_config *cfg, const char *s)

   Use the first device whose name contains the given string.  The
   special string ``#k``, where ``k`` is an integer, can be used to
   pick the *k*-th device, numbered from zero.  If used in conjunction
   with :c:func:`futhark_context_config_set_platform`, only the
   devices from matching platforms are considered.

.. c:function:: void futhark_context_config_set_unified_memory(struct futhark_context_config* cfg, int flag);

   Use "unified" memory for GPU arrays. This means arrays are located
   in memory that is also accessible from the CPU. The details depends
   on the backend and hardware in use. The following values are
   supported:

   * 0: never use unified memory (the default on ``hip``).

   * 1: always use unified memory.

   * 2: use managed memory if the device claims to support it (the
     default on ``cuda``).

   Currently this setting has no effect on OpenCL.

Exotic
~~~~~~

The following functions are not interesting to most users.

.. c:function:: void futhark_context_config_add_build_option(struct futhark_context_config *cfg, const char *opt)

   Add a build option to the kernel compiler. The options are passed to
   ``clBuildProgram`` for ``opencl``, ``nvrtcCompileProgram`` for ``cuda``, and
   ``hiprtcCompileProgram`` for ``hip``. See the documentation for these
   functions for the available options.

.. c:function:: void futhark_context_config_set_default_thread_block_size(struct futhark_context_config *cfg, int size)

   Set the default number of work-items in a thread block.

.. c:function:: void futhark_context_config_set_default_group_size(struct futhark_context_config *cfg, int size)

   Identical to
   :c:func:`futhark_context_config_set_default_thread_block_size`;
   provided for backwards compatibility.

.. c:function:: void futhark_context_config_set_default_grid_size(struct futhark_context_config *cfg, int num)

   Set the default number of thread blocks used for kernels.

.. c:function:: void futhark_context_config_set_default_num_groups(struct futhark_context_config *cfg, int num)

   Identical to
   :c:func:`futhark_context_config_set_default_grid_size`;
   provided for backwards compatibility.

.. c:function:: void futhark_context_config_set_default_tile_size(struct futhark_context_config *cfg, int num)

   Set the default tile size used when executing kernels that have
   been block tiled.

.. c:function:: void futhark_context_config_set_default_cache(struct futhark_context_config *cfg, int size);

   Set the amount of L2 cache, in bytes, assumed by the generated code. This is
   used to calibrate certain scheduling decisions. By default, this is queried
   from the device.

.. c:function:: void futhark_context_config_set_default_registers(struct futhark_context_config *cfg, int size);

   Set the number of registers available to each GPU thread block. By default,
   this is queried from the device.

.. c:function:: void futhark_context_config_set_default_reg_tile_size(struct futhark_context_config *cfg, int size);

   Set the default register tile size (in 32-bit words). Setting this to a large
   value can easily result in run-time failures.

.. c:function:: void futhark_context_config_set_default_threshold(struct futhark_context_config *cfg, int size);

   Set the default value for threshold tuning parameters. Intuitively, this is
   the amount of numbers needed to saturate the GPU.

.. c:function:: const char* futhark_context_config_get_program(struct futhark_context_config *cfg)

   Retrieve the embedded GPU program.  The context configuration keeps
   ownership, so don't free the string.

.. c:function:: void futhark_context_config_set_program(struct futhark_context_config *cfg, const char *program)

   Instead of using the embedded GPU program, use the provided string,
   which is copied by this function.

OpenCL
------

The following API functions are available only when using the
``opencl`` backend.

.. c:function:: void futhark_context_config_set_platform(struct futhark_context_config *cfg, const char *s)

   Use the first OpenCL platform whose name contains the given string.
   The special string ``#k``, where ``k`` is an integer, can be used
   to pick the *k*-th platform, numbered from zero.

.. c:function:: void futhark_context_config_select_device_interactively(struct futhark_context_config *cfg)

   Immediately conduct an interactive dialogue on standard output to
   select the platform and device from a list.

.. c:function:: void futhark_context_config_set_command_queue(struct futhark_context_config *cfg, cl_command_queue queue)

   Use exactly this command queue for the context.  If this is set,
   all other device/platform configuration options are ignored.  Once
   the context is active, the command queue belongs to Futhark and
   must not be used by anything else.  This is useful for
   implementing custom device selection logic in application code.

.. c:function:: cl_command_queue futhark_context_get_command_queue(struct futhark_context *ctx)

   Retrieve the command queue used by the Futhark context.  Be very
   careful with it - enqueueing your own work is unlikely to go well.

Exotic
~~~~~~

The following functions are used for debugging generated code or
advanced usage.

.. c:function:: void futhark_context_config_dump_binary_to(struct futhark_context_config *cfg, const char *s);

   During :c:func:`futhark_context_new`, after the embedded program has been
   compiled, write it to this file. Do not free the string until the context has
   been created.

.. c:function:: void futhark_context_config_load_binary_from(struct futhark_context_config *cfg, const char *path)

   During :c:func:`futhark_context_new`, read a compiled OpenCL binary from the
   given file instead of using the embedded program. Do not free the string
   until the context has been created.

.. c:function:: void futhark_context_config_list_devices(struct futhark_context_config *cfg);

   Print the available OpenCL platforms and devices to standard output. This is
   a crude facility, and you are better off using a proper tool such as
   ``clinfo``.

CUDA
----

The following API functions are available when using the ``cuda``
backend.

.. c:function:: void futhark_context_config_set_use_primary_context(struct futhark_context_config *cfg, int flag)

   With a nonzero flag, retain and use the device's *primary context* instead of
   creating a new CUDA context. This is useful for sharing device pointers with
   other libraries that also use the primary context, such as XLA, for example
   via :c:func:`futhark_new_raw_i32_1d` and :c:func:`futhark_values_raw_i32_1d`.
   Disabled by default.

Exotic
~~~~~~

The following functions are used for debugging generated code or
advanced usage.

.. c:function:: void futhark_context_config_dump_ptx_to(struct futhark_context_config *cfg, const char *path)

   During :c:func:`futhark_context_new`, dump the generated PTX code
   to the given file.

.. c:function:: void futhark_context_config_load_ptx_from(struct futhark_context_config *cfg, const char *path)

   During :c:func:`futhark_context_new`, read PTX code from the given
   file instead of using the embedded program.

HIP
---

No functions beyond the general GPU backend functions are available when using
the ``hip`` backend.

Metal
-----

The following API functions are available when using the ``metal``
backend.  Device memory is always shared with the host, so
:c:func:`futhark_context_config_set_unified_memory` has no effect.
Arrays passed to the ``futhark_new_raw`` functions must be
``id<MTLBuffer>`` objects (cast to ``void*``) on the same device as
the context, and must be resident, for example by adding them to a
residency set attached to the command queue.

.. c:function:: void futhark_context_config_list_devices(struct futhark_context_config *cfg)

   Print the available Metal devices on standard output.

The functions ``futhark_context_config_set_command_queue`` and
``futhark_context_get_command_queue`` set and retrieve the command
queue used by the context, which is an ``id<MTLCommandQueue>`` cast to
``void*``.  Setting a queue also determines the device.  Unlike with
OpenCL, operations are not put on the queue as they are issued: the
context accumulates them in a command buffer, which is only committed
to the queue when results are needed, most predictably by
:c:func:`futhark_context_sync`.  Call that function before using the
queue yourself, or the work of the context may not yet be on it.

``futhark_context_config_add_build_option`` accepts only preprocessor
definitions, of the form ``-DNAME`` or ``-DNAME=VALUE``.

Multicore
---------

The following API functions are available when using the ``multicore``
backend.

.. c:function:: void futhark_context_config_set_num_threads(struct futhark_context_config *cfg, int n)

   The number of threads used to run parallel operations.  If set to a
   value less than ``1``, then the runtime system will use one thread
   per detected core.

General guarantees
------------------

Calling an entry point, or interacting with Futhark values through the
functions listed above, has no system-wide side effects, such as
writing to the file system, launching processes, or performing network
connections.  Defects in the program or Futhark compiler itself can
with high probability result only in the consumption of CPU or GPU
resources, or a process crash.

Using the ``#[unsafe]`` attribute with in-place updates can result in
writes to arbitrary memory locations.  A malicious program can likely
exploit this to obtain arbitrary code execution, just as with any
insecure C program.  If you must run untrusted code, consider using
the ``--safe`` command line option to instruct the compiler to disable
``#[unsafe]``.

Initialising a Futhark context likewise has no side effects, except if
explicitly configured differently, such as by using
:c:func:`futhark_context_config_dump_binary_to`. In its default configuration,
Futhark will not access the file system.

Note that for the GPU backends, the underlying API (such as CUDA or
OpenCL) may perform file system operations during startup, and perhaps
for caching GPU kernels in some cases.  This is beyond Futhark's
control.

Violating the restrictions of consumption (see :ref:`api-consumption`) can
result in undefined behaviour. This does not matter for programs whose entry
points do not consume their input (:ref:`in-place-updates`).

.. _manifest:

Manifest
--------

When compiling with ``--library``, the C backends generate a
machine-readable *manifest* in JSON format that describes the API of
the compiled Futhark program. Specifically, the manifest contains:

* A mapping from the name of each entry point to:

  * The C function name of the entry point.

  * A list of all *inputs*, including their type (as a name) and
    *whether they are consuming*.

  * The *output*, including its type (as a name) and whether it is *fresh*.

  * A list of all *tuning parameters* that can influence the execution
    of this entry point.  These are not necessarily unique to the
    entry point.

  * A list of all *attributes* attached to the entry point. These are the string
    representation of the attributes and may require further parsing. Does not
    include attribute brackets used in the Futhark syntax, meaning that an
    attribute ``#[foo]`` becomes simply an entry ``"foo"`` in this list. The
    attributes appear in no particular order.

* A mapping from the name of each non-scalar type to:

  * The C type used to represent this type (which is in practice
    always a pointer of some kind).

  * What *kind* of type this is - either an *array* or an *opaque*.

  * For arrays, the element type and rank.

  * A mapping from *operations* to the names of the C functions that
    implement the operations for the type.  The types of the C
    functions are as documented above.  The following operations are
    listed:

    * For arrays: ``free``, ``shape``, ``values``, ``new``, ``index``, ``set``,
      ``new_raw``, ``values_raw``.

    * For opaques: ``free``, ``store``, ``restore``.

  * For opaques that are actually records (including tuples):

    * The list of fields, including their type and a projection
      function.  The field ordering here is the one expected by
      the *new* function.

    * The name of the C *new* function for creating a record from
      field values.

  * For opaques that are actually sum types (see :ref:`sums`):

    * The name of the C function that returns the number of the variant of a
      value (see :c:func:`futhark_variant_opaque_t`).

    * The list of variants, each with its name, the types of its payload, and
      the names of its *construct* and *destruct* functions (see
      :c:func:`futhark_new_opaque_t_foo` and
      :c:func:`futhark_destruct_opaque_t_foo`). The variants are numbered by
      their position in this list, and the payload ordering is the one expected
      by the *construct* function.

  * For opaques that are actually arrays of records:

    * The element type and rank.

    * The operations ``index``, ``shape``, ``zip``, ``new``, and ``set``.

    * The fields, which will be the fields of the element type, but
      with the dimensions prepended. These are the types of the
      arrays that should be passed to the ``zip`` function.

  * For other opaques that are actually arrays:

    * The element type and rank.

    * The operations ``index``, ``shape``, ``set``, and ``new``.


Manifests are defined by the following JSON Schema:

.. include:: manifest.schema.json
   :code: json

It is likely that we will add more fields in the future, but it is
unlikely that we will remove any.
