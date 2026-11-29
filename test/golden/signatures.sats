typedef seg = int
fun seg_reset(s: seg): void = "mac#c_seg_reset"
fun seg_magic(s: seg): int = "mac#c_seg_magic"
fun seg_size(s: seg): int
overload size with seg_size
praxi lemma_seg{n:nat}(int n): void
castfn seg2int(s: seg):<> int
// end of [seg2int]
fun{a:t@ype} seg_get(s: seg): a

fun seg_set(s: seg, x: int): void
val seg_zero: seg
