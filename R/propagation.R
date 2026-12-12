splice_bytes <- function(buf, offset, old_len, new_bytes) {
  head_part <- if (offset > 0L) buf[seq_len(offset)] else raw(0L)
  tail_start <- offset + old_len + 1L
  tail_part <- if (tail_start <= length(buf)) buf[seq.int(tail_start, length(buf))] else raw(0L)
  c(head_part, new_bytes, tail_part)
}

propagate_ancestor_sizes <- function(buf, cmap, parent_id, delta) {
  curr_id <- parent_id
  while (!is.na(curr_id)) {
    parent <- cmap[cmap$node_id == curr_id, , drop = FALSE]
    if (nrow(parent) != 1L) break
    
    # Check if this parent has a derived size sibling (e.g., LineLength or ChunkSize)
    siblings <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == parent$parent_id, , drop = FALSE]
    size_sib <- siblings[siblings$field_name %in% c("LineLength", "ChunkSize"), , drop = FALSE]
    if (nrow(size_sib) == 1L) {
      old_val <- cpp_decode_chunk(
        raw_vec            = buf,
        offset             = size_sib$offset[1L],
        byte_length        = size_sib$byte_length[1L],
        var_interpreter    = size_sib$var_interpreter[1L],
        is_variable_length = FALSE,
        context            = NULL
      )
      new_raw <- cpp_encode_chunk(
        val         = as.numeric(old_val) + delta,
        amiga_type  = size_sib$var_interpreter[1L],
        byte_length = size_sib$byte_length[1L],
        context     = NULL
      )
      buf <- splice_bytes(buf, size_sib$offset[1L], size_sib$byte_length[1L], new_raw)
    }
    curr_id <- parent$parent_id[1L]
  }
  buf
}
