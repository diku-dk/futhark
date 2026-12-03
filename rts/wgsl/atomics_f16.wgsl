// Atomic operations on f16, in the style of atomics.wgsl.

fn atomic_read_f16_global(p: ptr<storage, atomic<i32>, read_write>, offset: i32) -> f16 {
    return unpack_f16(atomicLoad(p), offset);
}

fn atomic_write_f16_global(p: ptr<storage, atomic<i32>, read_write>, offset: i32, val: f16) {
    atomic_write_i16_global(p, offset, bitcast<i32>(f16_to_bits(val)));
}

fn atomic_fadd_f16_global(p: ptr<storage, atomic<i32>, read_write>, offset: i32, x: f16) -> f16 {
    loop {
        let old = atomicLoad(p);
        let old_f16 = unpack_f16(old, offset);
        let val = bitcast<i32>(f16_to_bits(old_f16 + x) << bitcast<u32>(offset * 16));
        let rest = old & ~(0xffff << bitcast<u32>(offset * 16));

        if (atomicCompareExchangeWeak(p, old, val | rest).exchanged) {
            return old_f16;
        }
    }
}
