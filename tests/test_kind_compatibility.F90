PROGRAM test_kind_compatibility
   USE iso_fortran_env, ONLY: INT8, &
                              INT16, &
                              INT32, &
                              REAL64
   IMPLICIT NONE

   IF (storage_size(0_INT8) /= 8 .OR. range(0_INT8) /= 2) ERROR STOP "INT8 kind mismatch"
   IF (storage_size(0_INT16) /= 16 .OR. range(0_INT16) /= 4) ERROR STOP "INT16 kind mismatch"
   IF (storage_size(0_INT32) /= 32 .OR. range(0_INT32) /= 9) ERROR STOP "INT32 kind mismatch"
   IF (REAL64 /= KIND(0.0D0) .OR. &
         storage_size(0.0_REAL64) /= storage_size(0.0D0) .OR. &
         precision(0.0_REAL64) /= precision(0.0D0) .OR. &
         range(0.0_REAL64) /= range(0.0D0)) ERROR STOP "REAL64 is not double precision"
END PROGRAM test_kind_compatibility
