MODULE hspf_scratch_ccopy
   USE hspf_scratch_state, ONLY: &
         asvec => s_ccopy_asvec, &
         copyno => s_ccopy_copyno, &
         datim => s_ccopy_datim, &
         day => s_ccopy_day, &
         delt => s_ccopy_delt, &
         dumcop => s_ccopy_dumcop, &
         hr => s_ccopy_hr, &
         imnfp => s_ccopy_imnfp, &
         iptfp => s_ccopy_iptfp, &
         messu => s_ccopy_messu, &
         min => s_ccopy_min, &
         mnval => s_ccopy_mnval, &
         mon => s_ccopy_mon, &
         nday => s_ccopy_nday, &
         ndays => s_ccopy_ndays, &
         nmn => s_ccopy_nmn, &
         npt => s_ccopy_npt, &
         numbr => s_ccopy_numbr, &
         omnfp => s_ccopy_omnfp, &
         optfp => s_ccopy_optfp, &
         ptval => s_ccopy_ptval, &
         spafp => s_ccopy_spafp, &
         spaknd => s_ccopy_spaknd, &
         spivl => s_ccopy_spivl, &
         spnund => s_ccopy_spnund, &
         spopno => s_ccopy_spopno, &
         spout => s_ccopy_spout, &
         uunits => s_ccopy_uunits, &
         yr => s_ccopy_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         asvec, copyno, datim, day, delt, dumcop, hr, imnfp, &
         iptfp, messu, min, mnval, mon, nday, ndays, nmn, &
         npt, numbr, omnfp, optfp, ptval, spafp, spaknd, spivl, &
         spnund, spopno, spout, uunits, yr, maxosv, mxcat, mxcusr, &
         mxexit
END MODULE hspf_scratch_ccopy
