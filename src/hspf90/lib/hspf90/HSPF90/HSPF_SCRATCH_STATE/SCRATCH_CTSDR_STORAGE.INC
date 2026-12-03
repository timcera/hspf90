   ! CTSDR.INC
   INTEGER :: s_ctsdr_dsno, s_ctsdr_secure, s_ctsdr_frec, s_ctsdr_lrec, s_ctsdr_fpnt, &
         s_ctsdr_bpnt
   REAL :: s_ctsdr_tdrec(6)
   INTEGER :: s_ctsdr_tdreci(6)

   PUBLIC :: &
         s_ctsdr_dsno, s_ctsdr_secure, s_ctsdr_frec, s_ctsdr_lrec, s_ctsdr_fpnt, s_ctsdr_bpnt, s_ctsdr_tdrec, &
         s_ctsdr_tdreci

   EQUIVALENCE(s_ctsdr_dsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsdr_secure, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctsdr_frec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctsdr_lrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctsdr_fpnt, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctsdr_bpnt, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctsdr_dsno, s_ctsdr_tdrec(1)), (s_ctsdr_dsno, s_ctsdr_tdreci(1))
