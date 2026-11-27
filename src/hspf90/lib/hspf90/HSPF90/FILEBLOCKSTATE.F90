MODULE hspf_file_block_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: max_files = 100
   INTEGER, PUBLIC :: numfil, funit(max_files)
   CHARACTER(LEN=6), PUBLIC :: ftype(max_files)
   CHARACTER(LEN=64), PUBLIC :: fname(max_files)
END MODULE hspf_file_block_state
