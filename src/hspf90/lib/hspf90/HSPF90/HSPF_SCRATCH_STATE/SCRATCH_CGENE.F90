MODULE hspf_scratch_cgene
   USE hspf_scratch_state, ONLY: &
         asvec => s_cgene_asvec, &
         datim => s_cgene_datim, &
         day => s_cgene_day, &
         delt => s_cgene_delt, &
         dsfp1 => s_cgene_dsfp1, &
         dsfp2 => s_cgene_dsfp2, &
         dsfp3 => s_cgene_dsfp3, &
         dumgen => s_cgene_dumgen, &
         genrno => s_cgene_genrno, &
         hr => s_cgene_hr, &
         ivl => s_cgene_ivl, &
         ivl1 => s_cgene_ivl1, &
         k => s_cgene_k, &
         messu => s_cgene_messu, &
         min => s_cgene_min, &
         mon => s_cgene_mon, &
         msgfl => s_cgene_msgfl, &
         nday => s_cgene_nday, &
         ndays => s_cgene_ndays, &
         nterms => s_cgene_nterms, &
         nts => s_cgene_nts, &
         opcode => s_cgene_opcode, &
         spafp => s_cgene_spafp, &
         spaknd => s_cgene_spaknd, &
         spivl => s_cgene_spivl, &
         spnund => s_cgene_spnund, &
         spopno => s_cgene_spopno, &
         spout => s_cgene_spout, &
         sum => s_cgene_sum, &
         uunits => s_cgene_uunits, &
         yr => s_cgene_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         asvec, datim, day, delt, dsfp1, dsfp2, dsfp3, dumgen, &
         genrno, hr, ivl, ivl1, k, messu, min, mon, &
         msgfl, nday, ndays, nterms, nts, opcode, spafp, spaknd, &
         spivl, spnund, spopno, spout, sum, uunits, yr, maxosv, &
         mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cgene
