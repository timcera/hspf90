MODULE hspf_scratch_ctslx
   USE hspf_scratch_state, ONLY: &
         asvec => s_ctslx_asvec, &
         baseyr => s_ctslx_baseyr, &
         dscmpr => s_ctslx_dscmpr, &
         dsdelt => s_ctslx_dsdelt, &
         dsdsno => s_ctslx_dsdsno, &
         dsfrec => s_ctslx_dsfrec, &
         dslabl => s_ctslx_dslabl, &
         dslrec => s_ctslx_dslrec, &
         dssec => s_ctslx_dssec, &
         dum0 => s_ctslx_dum0, &
         dum1 => s_ctslx_dum1, &
         duml => s_ctslx_duml, &
         fmt => s_ctslx_fmt, &
         gapcod => s_ctslx_gapcod, &
         keys => s_ctslx_keys, &
         lastyr => s_ctslx_lastyr, &
         lblsz => s_ctslx_lblsz, &
         locatn => s_ctslx_locatn, &
         memnam => s_ctslx_memnam, &
         mkind => s_ctslx_mkind, &
         msub => s_ctslx_msub, &
         name => s_ctslx_name, &
         nmems => s_ctslx_nmems, &
         obstim => s_ctslx_obstim, &
         sta => s_ctslx_sta, &
         tbuff => s_ctslx_tbuff, &
         units => s_ctslx_units, &
         vofrwd => s_ctslx_vofrwd, &
         vokey => s_ctslx_vokey, &
         voyear => s_ctslx_voyear, &
         yearor => s_ctslx_yearor, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & asvec, baseyr, dscmpr, dsdelt, dsdsno, dsfrec, dslabl, dslrec, &
         & dssec, dum0, dum1, duml, fmt, gapcod, keys, lastyr, &
         & lblsz, locatn, memnam, mkind, msub, name, nmems, obstim, &
         & sta, tbuff, units, vofrwd, vokey, voyear, yearor, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_ctslx
