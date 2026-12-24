   INTEGER, PARAMETER :: scratch_storage_words = 10500000
   INTEGER :: hspf_scratch_storage(scratch_storage_words)
   COMMON /hspf_scratch_internal/ hspf_scratch_storage
   SAVE /hspf_scratch_internal/
