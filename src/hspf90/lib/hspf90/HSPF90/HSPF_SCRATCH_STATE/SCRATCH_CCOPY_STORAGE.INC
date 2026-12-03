   ! CCOPY.INC
   INTEGER :: s_ccopy_copyno, s_ccopy_npt, s_ccopy_nmn, s_ccopy_messu, s_ccopy_nday(12), &
         s_ccopy_yr, s_ccopy_mon, s_ccopy_day, s_ccopy_hr, s_ccopy_min, s_ccopy_ndays, &
         s_ccopy_spafp, s_ccopy_spaknd, s_ccopy_spivl, s_ccopy_spopno, s_ccopy_spout, &
         s_ccopy_uunits, s_ccopy_iptfp(20), s_ccopy_imnfp(20), s_ccopy_optfp(20), &
         s_ccopy_omnfp(20), s_ccopy_spnund
   REAL :: s_ccopy_delt, s_ccopy_ptval(20), s_ccopy_mnval(20)
   INTEGER :: s_ccopy_dumcop(17850)
   INTEGER :: s_ccopy_asvec(1), s_ccopy_numbr(2), s_ccopy_datim(5)

   PUBLIC :: &
         s_ccopy_copyno, s_ccopy_npt, s_ccopy_nmn, s_ccopy_messu, s_ccopy_nday, s_ccopy_yr, s_ccopy_mon, &
         s_ccopy_ndays, s_ccopy_spafp, s_ccopy_spaknd, s_ccopy_spivl, s_ccopy_spopno, s_ccopy_spout, &
         s_ccopy_uunits, s_ccopy_iptfp, s_ccopy_imnfp, s_ccopy_optfp, s_ccopy_omnfp, s_ccopy_spnund, s_ccopy_delt, &
         s_ccopy_ptval, s_ccopy_mnval, s_ccopy_numbr, s_ccopy_datim

   EQUIVALENCE &
         (s_ccopy_copyno, hspf_scratch_storage(1)), (s_ccopy_npt, hspf_scratch_storage(2)), &
         (s_ccopy_nmn, hspf_scratch_storage(3)), (s_ccopy_messu, hspf_scratch_storage(4)), &
         (s_ccopy_delt, hspf_scratch_storage(5)), (s_ccopy_nday, hspf_scratch_storage(6)), &
         (s_ccopy_yr, hspf_scratch_storage(18)), (s_ccopy_mon, hspf_scratch_storage(19)), &
         (s_ccopy_day, hspf_scratch_storage(20)), (s_ccopy_hr, hspf_scratch_storage(21)), &
         (s_ccopy_min, hspf_scratch_storage(22)), (s_ccopy_ndays, hspf_scratch_storage(23)), &
         (s_ccopy_spafp, hspf_scratch_storage(24)), (s_ccopy_spaknd, hspf_scratch_storage(25)), &
         (s_ccopy_spivl, hspf_scratch_storage(26)), (s_ccopy_spopno, hspf_scratch_storage(27)), &
         (s_ccopy_spout, hspf_scratch_storage(28)), (s_ccopy_uunits, hspf_scratch_storage(29)), &
         (s_ccopy_iptfp, hspf_scratch_storage(30)), (s_ccopy_imnfp, hspf_scratch_storage(50)), &
         (s_ccopy_optfp, hspf_scratch_storage(70)), (s_ccopy_omnfp, hspf_scratch_storage(90)), &
         (s_ccopy_ptval, hspf_scratch_storage(110)), (s_ccopy_mnval, hspf_scratch_storage(130)), &
         (s_ccopy_spnund, hspf_scratch_storage(150)), (s_ccopy_dumcop, hspf_scratch_storage(151))
   EQUIVALENCE(s_ccopy_asvec, s_ccopy_copyno), (s_ccopy_numbr, s_ccopy_npt), (s_ccopy_datim, &
         s_ccopy_yr)
