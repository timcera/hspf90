MODULE hspf_scratch_crept_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CREPT_STORAGE.INC'
END MODULE hspf_scratch_crept_storage

MODULE hspf_scratch_crept
   USE hspf_scratch_crept_storage, ONLY: &
         accum => s_crept_accum, &
         conid => s_crept_conid, &
         curtim => s_crept_curtim, &
         cwid => s_crept_cwid, &
         datim => s_crept_datim, &
         decpla => s_crept_decpla, &
         delt => s_crept_delt, &
         edayfg => s_crept_edayfg, &
         emonfg => s_crept_emonfg, &
         epyrfg => s_crept_epyrfg, &
         formfg => s_crept_formfg, &
         ifp => s_crept_ifp, &
         ivl => s_crept_ivl, &
         ivl1 => s_crept_ivl1, &
         maxacc => s_crept_maxacc, &
         maxcon => s_crept_maxcon, &
         maxsrc => s_crept_maxsrc, &
         maxtim => s_crept_maxtim, &
         messu => s_crept_messu, &
         msgfl => s_crept_msgfl, &
         mtim => s_crept_mtim, &
         ncon => s_crept_ncon, &
         nday => s_crept_nday, &
         ndays => s_crept_ndays, &
         nsrc => s_crept_nsrc, &
         pcode => s_crept_pcode, &
         pivlno => s_crept_pivlno, &
         plin => s_crept_plin, &
         pwid => s_crept_pwid, &
         pyrend => s_crept_pyrend, &
         reptfl => s_crept_reptfl, &
         reptno => s_crept_reptno, &
         rptinf => s_crept_rptinf, &
         sdate => s_crept_sdate, &
         sdig => s_crept_sdig, &
         srched => s_crept_srched, &
         srcid => s_crept_srcid, &
         srctrc => s_crept_srctrc, &
         sttrfg => s_crept_sttrfg, &
         timhed => s_crept_timhed, &
         timlab => s_crept_timlab, &
         timtrc => s_crept_timtrc, &
         title => s_crept_title, &
         trncod => s_crept_trncod, &
         trnkwd => s_crept_trnkwd, &
         uunits => s_crept_uunits
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         accum, conid, curtim, cwid, datim, decpla, delt, edayfg, emonfg, epyrfg, formfg, ifp, &
         ivl, ivl1, maxacc, &
         maxcon, maxsrc, maxtim, messu, msgfl, mtim, ncon, nday, ndays, nsrc, pcode, pivlno, plin&
         , pwid, pyrend, &
         reptfl, reptno, rptinf, sdate, sdig, srched, srcid, srctrc, sttrfg, timhed, timlab, &
         timtrc, title, trncod, &
         trnkwd, uunits
END MODULE hspf_scratch_crept
