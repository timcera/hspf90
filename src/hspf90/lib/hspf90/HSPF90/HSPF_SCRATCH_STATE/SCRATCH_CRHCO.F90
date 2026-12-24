MODULE hspf_scratch_crhco_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHCO_STORAGE.INC'
END MODULE hspf_scratch_crhco_storage

MODULE hspf_scratch_crhco
   USE hspf_scratch_crhco_storage, ONLY: &
         bflag => s_crhco_bflag, &
         cconcd => s_crhco_cconcd, &
         cconv => s_crhco_cconv, &
         cncf1 => s_crhco_cncf1, &
         cncf2 => s_crhco_cncf2, &
         cncf3 => s_crhco_cncf3, &
         cncf4 => s_crhco_cncf4, &
         cnfp => s_crhco_cnfp, &
         cnif => s_crhco_cnif, &
         cnst => s_crhco_cnst, &
         cnwcnt => s_crhco_cnwcnt, &
         coacfp => s_crhco_coacfp, &
         coacnm => s_crhco_coacnm, &
         coaddr => s_crhco_coaddr, &
         coaddx => s_crhco_coaddx, &
         coadep => s_crhco_coadep, &
         coadfg => s_crhco_coadfg, &
         coadpx => s_crhco_coadpx, &
         coadwt => s_crhco_coadwt, &
         coadwx => s_crhco_coadwx, &
         coaffp => s_crhco_coaffp, &
         coafxm => s_crhco_coafxm, &
         con => s_crhco_con, &
         conid => s_crhco_conid, &
         cqtyid => s_crhco_cqtyid, &
         datim => s_crhco_datim, &
         day => s_crhco_day, &
         delt60 => s_crhco_delt60, &
         eovol => s_crhco_eovol, &
         erovol => s_crhco_erovol, &
         hydrfg => s_crhco_hydrfg, &
         icnfp => s_crhco_icnfp, &
         icon => s_crhco_icon, &
         ivl1 => s_crhco_ivl1, &
         messu => s_crhco_messu, &
         mon => s_crhco_mon, &
         msgfl => s_crhco_msgfl, &
         mxcon2 => s_crhco_mxcon2, &
         mxcons => s_crhco_mxcons, &
         ncons => s_crhco_ncons, &
         ndays => s_crhco_ndays, &
         nexits => s_crhco_nexits, &
         nxtmon => s_crhco_nxtmon, &
         ocnfp => s_crhco_ocnfp, &
         ocon => s_crhco_ocon, &
         pflag => s_crhco_pflag, &
         prec => s_crhco_prec, &
         precfp => s_crhco_precfp, &
         rccnfp => s_crhco_rccnfp, &
         rchno => s_crhco_rchno, &
         rcon => s_crhco_rcon, &
         rocnfp => s_crhco_rocnfp, &
         rocon => s_crhco_rocon, &
         safp => s_crhco_safp, &
         sarea => s_crhco_sarea, &
         sovol => s_crhco_sovol, &
         srovol => s_crhco_srovol, &
         uunits => s_crhco_uunits, &
         vol => s_crhco_vol, &
         vols => s_crhco_vols
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         bflag, cconcd, cconv, cncf1, cncf2, cncf3, cncf4, cnfp, cnif, cnst, cnwcnt, coacfp, &
         coacnm, coaddr, coaddx, &
         coadep, coadfg, coadpx, coadwt, coadwx, coaffp, coafxm, con, conid, cqtyid, datim, day, &
         delt60, eovol, &
         erovol, hydrfg, icnfp, icon, ivl1, messu, mon, msgfl, mxcon2, mxcons, ncons, ndays, &
         nexits, nxtmon, ocnfp, &
         ocon, pflag, prec, precfp, rccnfp, rchno, rcon, rocnfp, rocon, safp, sarea, sovol, &
         srovol, uunits, vol, &
         vols
END MODULE hspf_scratch_crhco
