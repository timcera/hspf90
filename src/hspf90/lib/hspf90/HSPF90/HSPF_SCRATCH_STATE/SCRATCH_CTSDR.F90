MODULE hspf_scratch_ctsdr

   USE hspf_scratch_state, ONLY: &
         bpnt => s_ctsdr_bpnt, &
         dsno => s_ctsdr_dsno, &
         fpnt => s_ctsdr_fpnt, &
         frec => s_ctsdr_frec, &
         lrec => s_ctsdr_lrec, &
         secure => s_ctsdr_secure, &
         tdrec => s_ctsdr_tdrec, &
         tdreci => s_ctsdr_tdreci

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: bpnt, dsno, fpnt, frec, lrec, secure, tdrec, tdreci

END MODULE hspf_scratch_ctsdr
