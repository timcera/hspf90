   ! CTSDE.INC
   INTEGER :: s_ctsde_filesz, s_ctsde_tdfrec, s_ctsde_tdlrec, s_ctsde_freesp, s_ctsde_tdds, &
         s_ctsde_totds, s_ctsde_fds, s_ctsde_reclg, s_ctsde_tlblsz, s_ctsde_tdsize, s_ctsde_tsstyp, &
         s_ctsde_dummy, s_ctsde_dumx(4)
   INTEGER :: s_ctsde_asvec(2)
   REAL :: s_ctsde_tssdes(12)

   PUBLIC :: &
         s_ctsde_filesz, s_ctsde_tdfrec, s_ctsde_tdlrec, s_ctsde_freesp, s_ctsde_tdds, s_ctsde_totds, s_ctsde_fds, &
         s_ctsde_reclg, s_ctsde_tlblsz, s_ctsde_tdsize, s_ctsde_tsstyp, s_ctsde_dummy, s_ctsde_dumx, s_ctsde_asvec, &
         s_ctsde_tssdes

   EQUIVALENCE(s_ctsde_filesz, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsde_tdfrec, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctsde_tdlrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctsde_freesp, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctsde_tdds, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctsde_TOtds, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctsde_fds, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctsde_reclg, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctsde_tlblsz, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctsde_tdsize, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctsde_tsstyp, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctsde_dummy, hspf_scratch_storage(12))
   EQUIVALENCE(s_ctsde_dumx, hspf_scratch_storage(13))
   EQUIVALENCE(s_ctsde_filesz, s_ctsde_tssdes(1)), (s_ctsde_filesz, s_ctsde_asvec(1))
