MODULE hspf_scratch_ciliq_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILIQ_STORAGE.INC'
END MODULE hspf_scratch_ciliq_storage

MODULE hspf_scratch_ciliq
   USE hspf_scratch_ciliq_storage, ONLY: &
         acqop => s_ciliq_acqop, &
         acqopm => s_ciliq_acqopm, &
         bflag => s_ciliq_bflag, &
         datim => s_ciliq_datim, &
         day => s_ciliq_day, &
         dayfg => s_ciliq_dayfg, &
         delt60 => s_ciliq_delt60, &
         iqacfp => s_ciliq_iqacfp, &
         iqacnm => s_ciliq_iqacnm, &
         iqaddr => s_ciliq_iqaddr, &
         iqaddx => s_ciliq_iqaddx, &
         iqadep => s_ciliq_iqadep, &
         iqadfg => s_ciliq_iqadfg, &
         iqadpx => s_ciliq_iqadpx, &
         iqadwt => s_ciliq_iqadwt, &
         iqadwx => s_ciliq_iqadwx, &
         iqaffp => s_ciliq_iqaffp, &
         iqafxm => s_ciliq_iqafxm, &
         iqcf1 => s_ciliq_iqcf1, &
         iqcf2 => s_ciliq_iqcf2, &
         iqcf3 => s_ciliq_iqcf3, &
         iqcf4 => s_ciliq_iqcf4, &
         iqif => s_ciliq_iqif, &
         ivl1 => s_ciliq_ivl1, &
         iwatfg => s_ciliq_iwatfg, &
         iwgfg => s_ciliq_iwgfg, &
         lifac => s_ciliq_lifac, &
         lsno => s_ciliq_lsno, &
         messu => s_ciliq_messu, &
         mon => s_ciliq_mon, &
         msgfl => s_ciliq_msgfl, &
         mxqal2 => s_ciliq_mxqal2, &
         mxqual => s_ciliq_mxqual, &
         ndays => s_ciliq_ndays, &
         nqof => s_ciliq_nqof, &
         nqsd => s_ciliq_nqsd, &
         nqual => s_ciliq_nqual, &
         nxtmon => s_ciliq_nxtmon, &
         pflag => s_ciliq_pflag, &
         potfw => s_ciliq_potfw, &
         potfwm => s_ciliq_potfwm, &
         prec => s_ciliq_prec, &
         precfp => s_ciliq_precfp, &
         qsdfg => s_ciliq_qsdfg, &
         qsdfp => s_ciliq_qsdfp, &
         qsofg => s_ciliq_qsofg, &
         qsofp => s_ciliq_qsofp, &
         qtyid => s_ciliq_qtyid, &
         qualid => s_ciliq_qualid, &
         remqom => s_ciliq_remqom, &
         remqop => s_ciliq_remqop, &
         sldfg => s_ciliq_sldfg, &
         sliqo => s_ciliq_sliqo, &
         sliqox => s_ciliq_sliqox, &
         sliqsp => s_ciliq_sliqsp, &
         sliqsx => s_ciliq_sliqsx, &
         slsdfp => s_ciliq_slsdfp, &
         slsld => s_ciliq_slsld, &
         sofp => s_ciliq_sofp, &
         soqc => s_ciliq_soqc, &
         soqcfp => s_ciliq_soqcfp, &
         soqfp => s_ciliq_soqfp, &
         soqo => s_ciliq_soqo, &
         soqoc => s_ciliq_soqoc, &
         soqocx => s_ciliq_soqocx, &
         soqofp => s_ciliq_soqofp, &
         soqs => s_ciliq_soqs, &
         soqsfp => s_ciliq_soqsfp, &
         soqsp => s_ciliq_soqsp, &
         soqspx => s_ciliq_soqspx, &
         soqual => s_ciliq_soqual, &
         sosdfp => s_ciliq_sosdfp, &
         sosld => s_ciliq_sosld, &
         sqo => s_ciliq_sqo, &
         sqofp => s_ciliq_sqofp, &
         suro => s_ciliq_suro, &
         uunits => s_ciliq_uunits, &
         vpfwfg => s_ciliq_vpfwfg, &
         vqofg => s_ciliq_vqofg, &
         wsfac => s_ciliq_wsfac
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         acqop, acqopm, bflag, datim, day, dayfg, delt60, iqacfp, iqacnm, iqaddr, iqaddx, iqadep, &
         iqadfg, iqadpx, &
         iqadwt, iqadwx, iqaffp, iqafxm, iqcf1, iqcf2, iqcf3, iqcf4, iqif, ivl1, iwatfg, iwgfg, &
         lifac, lsno, messu, &
         mon, msgfl, mxqal2, mxqual, ndays, nqof, nqsd, nqual, nxtmon, pflag, potfw, potfwm, prec&
         , precfp, qsdfg, &
         qsdfp, qsofg, qsofp, qtyid, qualid, remqom, remqop, sldfg, sliqo, sliqox, sliqsp, sliqsx&
         , slsdfp, slsld, &
         sofp, soqc, soqcfp, soqfp, soqo, soqoc, soqocx, soqofp, soqs, soqsfp, soqsp, soqspx, &
         soqual, sosdfp, sosld, &
         sqo, sqofp, suro, uunits, vpfwfg, vqofg, wsfac
END MODULE hspf_scratch_ciliq
