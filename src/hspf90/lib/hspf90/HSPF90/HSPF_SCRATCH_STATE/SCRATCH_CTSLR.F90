MODULE hspf_scratch_ctslr_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSLR_STORAGE.INC'
END MODULE hspf_scratch_ctslr_storage

MODULE hspf_scratch_ctslr

   USE hspf_scratch_ctslr_storage, ONLY: &
         baseyr => s_ctslr_baseyr, &
         dscmpr => s_ctslr_dscmpr, &
         dsdelt => s_ctslr_dsdelt, &
         dsdsno => s_ctslr_dsdsno, &
         dsfrec => s_ctslr_dsfrec, &
         dslabl => s_ctslr_dslabl, &
         dslrec => s_ctslr_dslrec, &
         dssec => s_ctslr_dssec, &
         dumlab => s_ctslr_dumlab, &
         fmt => s_ctslr_fmt, &
         gapcod => s_ctslr_gapcod, &
         keys => s_ctslr_keys, &
         lastyr => s_ctslr_lastyr, &
         lblsz => s_ctslr_lblsz, &
         locatn => s_ctslr_locatn, &
         memnam => s_ctslr_memnam, &
         mkind => s_ctslr_mkind, &
         msub => s_ctslr_msub, &
         name => s_ctslr_name, &
         nmems => s_ctslr_nmems, &
         obstim => s_ctslr_obstim, &
         sta => s_ctslr_sta, &
         tbuff => s_ctslr_tbuff, &
         units => s_ctslr_units, &
         vofrwd => s_ctslr_vofrwd, &
         vokey => s_ctslr_vokey, &
         voyear => s_ctslr_voyear, &
         yearor => s_ctslr_yearor

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: baseyr, dscmpr, dsdelt, dsdsno, dsfrec, dslabl, dslrec, dssec, dumlab, fmt, gapcod, &
         keys, lastyr, &
         lblsz, locatn, memnam, mkind, msub, name, nmems, obstim, sta, tbuff, units, vofrwd, &
         vokey, voyear, yearor

END MODULE hspf_scratch_ctslr
