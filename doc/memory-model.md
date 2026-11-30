The starting point for CN's memory object model is VIP, as defined in

  "VIP: Verifying Real-World C Idioms with Integer-Pointer Casts",
  LEPIGRE, SAMMLER, MEMARIAN, KREBBERS, DREYER, SEWELL, in POPL'22.
  
but then diverges from it in a few choices, to be documented here.

<Details to be filled in here.>

- CN encodes pointer values effectively as `Null | Pointer of (addr,
  prov)` (so non-NULL pointers always have some provenance value, but
  it might be an unknown one).

- When using from_bytes to convert a collection of bytes into a
  pointer, the rule for how provenances are combined
  ("combine-provenance") is stricter: for the resulting pointer value
  to have a defined provenance p, all bytes involved in the conversion
  have to have provenance 'Some p' (for the same p), whereas the
  original VIP definition permitted some (but not all) provenances to
  have provenance 'None'.
