   ! CGENE.INC
   INTEGER :: s_cgene_messu, s_cgene_msgfl, s_cgene_genrno, s_cgene_nday(12), s_cgene_yr, &
         s_cgene_mon, s_cgene_day, s_cgene_hr, s_cgene_min, s_cgene_ndays, s_cgene_spafp, &
         s_cgene_spaknd, s_cgene_spivl, s_cgene_spopno, s_cgene_spout, s_cgene_spnund, &
         s_cgene_uunits, s_cgene_opcode, s_cgene_nterms, s_cgene_ivl, s_cgene_ivl1, s_cgene_nts, &
         s_cgene_dsfp1(20), s_cgene_dsfp2(20), s_cgene_dsfp3(20)
   REAL :: s_cgene_delt, s_cgene_k(7), s_cgene_sum(20)
   INTEGER :: s_cgene_dumgen(17879)
   INTEGER :: s_cgene_asvec(1), s_cgene_datim(5)

   PUBLIC :: &
         s_cgene_messu, s_cgene_msgfl, s_cgene_genrno, s_cgene_nday, s_cgene_yr, s_cgene_mon, s_cgene_ndays, &
         s_cgene_spafp, s_cgene_spaknd, s_cgene_spivl, s_cgene_spopno, s_cgene_spout, s_cgene_spnund, &
         s_cgene_uunits, s_cgene_opcode, s_cgene_nterms, s_cgene_ivl, s_cgene_ivl1, s_cgene_nts, s_cgene_dsfp1, &
         s_cgene_dsfp2, s_cgene_dsfp3, s_cgene_delt, s_cgene_k, s_cgene_sum, s_cgene_datim

   EQUIVALENCE &
         (s_cgene_messu, hspf_scratch_storage(1)), (s_cgene_msgfl, hspf_scratch_storage(2)), &
         (s_cgene_genrno, hspf_scratch_storage(3)), (s_cgene_delt, hspf_scratch_storage(4)), &
         (s_cgene_nday, hspf_scratch_storage(5)), (s_cgene_yr, hspf_scratch_storage(17)), &
         (s_cgene_mon, hspf_scratch_storage(18)), (s_cgene_day, hspf_scratch_storage(19)), &
         (s_cgene_hr, hspf_scratch_storage(20)), (s_cgene_min, hspf_scratch_storage(21)), &
         (s_cgene_ndays, hspf_scratch_storage(22)), (s_cgene_spafp, hspf_scratch_storage(23)), &
         (s_cgene_spaknd, hspf_scratch_storage(24)), (s_cgene_spivl, hspf_scratch_storage(25)), &
         (s_cgene_spopno, hspf_scratch_storage(26)), (s_cgene_spout, hspf_scratch_storage(27)), &
         (s_cgene_spnund, hspf_scratch_storage(28)), (s_cgene_uunits, hspf_scratch_storage(29)), &
         (s_cgene_opcode, hspf_scratch_storage(30)), (s_cgene_nterms, hspf_scratch_storage(31)), &
         (s_cgene_k, hspf_scratch_storage(32)), (s_cgene_sum, hspf_scratch_storage(39)), &
         (s_cgene_ivl, hspf_scratch_storage(59)), (s_cgene_ivl1, hspf_scratch_storage(60)), &
         (s_cgene_nts, hspf_scratch_storage(61)), (s_cgene_dsfp1, hspf_scratch_storage(62)), &
         (s_cgene_dsfp2, hspf_scratch_storage(82)), (s_cgene_dsfp3, hspf_scratch_storage(102)), &
         (s_cgene_dumgen, hspf_scratch_storage(122))
   EQUIVALENCE(s_cgene_asvec, s_cgene_messu), (s_cgene_datim, s_cgene_yr)
