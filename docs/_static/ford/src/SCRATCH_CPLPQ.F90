MODULE hspf_scratch_cplpq_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPQ_STORAGE.INC'
END MODULE hspf_scratch_cplpq_storage

MODULE hspf_scratch_cplpq
   USE hspf_scratch_cplpq_storage, ONLY: &
         acqop => s_cplpq_acqop, acqopm => s_cplpq_acqopm, agwli => s_cplpq_agwli, agwo => s_cplpq_agwo, &
         alifp => s_cplpq_alifp, aliqc => s_cplpq_aliqc, aliqcx => s_cplpq_aliqcx, aofp => s_cplpq_aofp, &
         aoqc => s_cplpq_aoqc, aoqce => s_cplpq_aoqce, aoqcfp => s_cplpq_aoqcfp, aoqcm => s_cplpq_aoqcm, &
         aoqfp => s_cplpq_aoqfp, aoqual => s_cplpq_aoqual, bflag => s_cplpq_bflag, csdfp => s_cplpq_csdfp, &
         datim => s_cplpq_datim, day => s_cplpq_day, dayfg => s_cplpq_dayfg, delt60 => s_cplpq_delt60, &
         ifwli => s_cplpq_ifwli, ifwo => s_cplpq_ifwo, ilifp => s_cplpq_ilifp, iliqc => s_cplpq_iliqc, &
         iliqcx => s_cplpq_iliqcx, iofp => s_cplpq_iofp, ioqc => s_cplpq_ioqc, ioqce => s_cplpq_ioqce, &
         ioqcfp => s_cplpq_ioqcfp, ioqcm => s_cplpq_ioqcm, ioqfp => s_cplpq_ioqfp, ioqual => s_cplpq_ioqual, &
         isqo => s_cplpq_isqo, isqofp => s_cplpq_isqofp, ivl1 => s_cplpq_ivl1, lifac => s_cplpq_lifac, &
         lsno => s_cplpq_lsno, messu => s_cplpq_messu, mon => s_cplpq_mon, msgfl => s_cplpq_msgfl, &
         mxqal2 => s_cplpq_mxqal2, mxqual => s_cplpq_mxqual, ndays => s_cplpq_ndays, nqgw => s_cplpq_nqgw, &
         nqif => s_cplpq_nqif, nqof => s_cplpq_nqof, nqsd => s_cplpq_nqsd, nqual => s_cplpq_nqual, &
         nxtmon => s_cplpq_nxtmon, pero => s_cplpq_pero, pflag => s_cplpq_pflag, pofp => s_cplpq_pofp, &
         poqc => s_cplpq_poqc, poqcfp => s_cplpq_poqcfp, poqfp => s_cplpq_poqfp, poqual => s_cplpq_poqual, &
         potfs => s_cplpq_potfs, potfsm => s_cplpq_potfsm, potfw => s_cplpq_potfw, potfwm => s_cplpq_potfwm, &
         pqacfp => s_cplpq_pqacfp, pqacnm => s_cplpq_pqacnm, pqaddr => s_cplpq_pqaddr, pqaddx => s_cplpq_pqaddx, &
         pqadep => s_cplpq_pqadep, pqadfg => s_cplpq_pqadfg, pqadpx => s_cplpq_pqadpx, pqadwt => s_cplpq_pqadwt, &
         pqadwx => s_cplpq_pqadwx, pqaffp => s_cplpq_pqaffp, pqafxm => s_cplpq_pqafxm, pqcf1 => s_cplpq_pqcf1, &
         pqcf2 => s_cplpq_pqcf2, pqcf3 => s_cplpq_pqcf3, pqcf4 => s_cplpq_pqcf4, pqcf5 => s_cplpq_pqcf5, &
         pqcf6 => s_cplpq_pqcf6, pqcf7 => s_cplpq_pqcf7, pqif => s_cplpq_pqif, prec => s_cplpq_prec, &
         precfp => s_cplpq_precfp, pwatfg => s_cplpq_pwatfg, pwgfg => s_cplpq_pwgfg, qagwfg => s_cplpq_qagwfg, &
         qagwfp => s_cplpq_qagwfp, qifwfg => s_cplpq_qifwfg, qifwfp => s_cplpq_qifwfp, qsdfg => s_cplpq_qsdfg, &
         qsdfp => s_cplpq_qsdfp, qsofg => s_cplpq_qsofg, qsofp => s_cplpq_qsofp, qtyid => s_cplpq_qtyid, &
         qualid => s_cplpq_qualid, remqom => s_cplpq_remqom, remqop => s_cplpq_remqop, scqsfp => s_cplpq_scqsfp, &
         scrqs => s_cplpq_scrqs, scrsd => s_cplpq_scrsd, sedfg => s_cplpq_sedfg, sliqo => s_cplpq_sliqo, &
         sliqox => s_cplpq_sliqox, sliqsp => s_cplpq_sliqsp, sliqsx => s_cplpq_sliqsx, slsdfp => s_cplpq_slsdfp, &
         slsed => s_cplpq_slsed, sofp => s_cplpq_sofp, soqc => s_cplpq_soqc, soqcfp => s_cplpq_soqcfp, &
         soqfp => s_cplpq_soqfp, soqo => s_cplpq_soqo, soqoc => s_cplpq_soqoc, soqocx => s_cplpq_soqocx, &
         soqofp => s_cplpq_soqofp, soqs => s_cplpq_soqs, soqsfp => s_cplpq_soqsfp, soqsp => s_cplpq_soqsp, &
         soqspx => s_cplpq_soqspx, soqual => s_cplpq_soqual, sqo => s_cplpq_sqo, sqofp => s_cplpq_sqofp, &
         suro => s_cplpq_suro, uunits => s_cplpq_uunits, vaqcfg => s_cplpq_vaqcfg, viqcfg => s_cplpq_viqcfg, &
         vpfsfg => s_cplpq_vpfsfg, vpfwfg => s_cplpq_vpfwfg, vqofg => s_cplpq_vqofg, washqs => s_cplpq_washqs, &
         wsdfp => s_cplpq_wsdfp, wsfac => s_cplpq_wsfac, wsqsfp => s_cplpq_wsqsfp, wssd => s_cplpq_wssd
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         acqop, acqopm, agwli, agwo, alifp, aliqc, aliqcx, aofp, aoqc, aoqce, aoqcfp, aoqcm, &
         aoqfp, aoqual, bflag, &
         csdfp, datim, day, dayfg, delt60, ifwli, ifwo, ilifp, iliqc, iliqcx, iofp, ioqc, ioqce, &
         ioqcfp, ioqcm, &
         ioqfp, ioqual, isqo, isqofp, ivl1, lifac, lsno, messu, mon, msgfl, mxqal2, mxqual, ndays&
         , nqgw, nqif, nqof, &
         nqsd, nqual, nxtmon, pero, pflag, pofp, poqc, poqcfp, poqfp, poqual, potfs, potfsm, &
         potfw, potfwm, pqacfp, &
         pqacnm, pqaddr, pqaddx, pqadep, pqadfg, pqadpx, pqadwt, pqadwx, pqaffp, pqafxm, pqcf1, &
         pqcf2, pqcf3, pqcf4, &
         pqcf5, pqcf6, pqcf7, pqif, prec, precfp, pwatfg, pwgfg, qagwfg, qagwfp, qifwfg, qifwfp, &
         qsdfg, qsdfp, &
         qsofg, qsofp, qtyid, qualid, remqom, remqop, scqsfp, scrqs, scrsd, sedfg, sliqo, sliqox, &
         sliqsp, sliqsx, &
         slsdfp, slsed, sofp, soqc, soqcfp, soqfp, soqo, soqoc, soqocx, soqofp, soqs, soqsfp, &
         soqsp, soqspx, soqual, &
         sqo, sqofp, suro, uunits, vaqcfg, viqcfg, vpfsfg, vpfwfg, vqofg, washqs, wsdfp, wsfac, &
         wsqsfp, wssd
END MODULE hspf_scratch_cplpq
