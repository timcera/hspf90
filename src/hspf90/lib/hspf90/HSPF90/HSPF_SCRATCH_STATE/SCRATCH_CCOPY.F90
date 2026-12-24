MODULE hspf_scratch_ccopy_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CCOPY_STORAGE.INC'
END MODULE hspf_scratch_ccopy_storage

MODULE hspf_scratch_ccopy
   USE hspf_scratch_ccopy_storage, ONLY: &
         copyno => s_ccopy_copyno, &
         datim => s_ccopy_datim, &
         delt => s_ccopy_delt, &
         imnfp => s_ccopy_imnfp, &
         iptfp => s_ccopy_iptfp, &
         messu => s_ccopy_messu, &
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
         yr => s_ccopy_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         copyno, datim, delt, imnfp, iptfp, messu, mnval, mon, nday, ndays, nmn, npt, numbr, &
         omnfp, optfp, ptval, &
         spafp, spaknd, spivl, spnund, spopno, spout, uunits, yr
END MODULE hspf_scratch_ccopy
