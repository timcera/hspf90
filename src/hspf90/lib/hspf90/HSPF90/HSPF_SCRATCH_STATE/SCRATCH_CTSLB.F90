MODULE hspf_scratch_ctslb_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSLB_STORAGE.INC'
END MODULE hspf_scratch_ctslb_storage

MODULE hspf_scratch_ctslb

   USE hspf_scratch_ctslb_storage, ONLY: &
         baseyr => s_ctslb_baseyr, &
         dscmpr => s_ctslb_dscmpr, &
         dsdelt => s_ctslb_dsdelt, &
         dsdsno => s_ctslb_dsdsno, &
         dsfrec => s_ctslb_dsfrec, &
         dslabl => s_ctslb_dslabl, &
         dslrec => s_ctslb_dslrec, &
         dssec => s_ctslb_dssec, &
         duml => s_ctslb_duml, &
         fmt => s_ctslb_fmt, &
         gapcod => s_ctslb_gapcod, &
         keys => s_ctslb_keys, &
         lastyr => s_ctslb_lastyr, &
         lblsz => s_ctslb_lblsz, &
         locatn => s_ctslb_locatn, &
         memnam => s_ctslb_memnam, &
         mkind => s_ctslb_mkind, &
         msub => s_ctslb_msub, &
         name => s_ctslb_name, &
         nmems => s_ctslb_nmems, &
         obstim => s_ctslb_obstim, &
         sta => s_ctslb_sta, &
         units => s_ctslb_units, &
         vofrwd => s_ctslb_vofrwd, &
         vokey => s_ctslb_vokey, &
         voyear => s_ctslb_voyear, &
         yearor => s_ctslb_yearor

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: baseyr, dscmpr, dsdelt, dsdsno, dsfrec, dslabl, dslrec, dssec, duml, fmt, gapcod, keys&
         , lastyr, &
         lblsz, locatn, memnam, mkind, msub, name, nmems, obstim, sta, units, vofrwd, vokey, &
         voyear, yearor

END MODULE hspf_scratch_ctslb
