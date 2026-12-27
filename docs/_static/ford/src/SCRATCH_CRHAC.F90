MODULE hspf_scratch_crhac_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHAC_STORAGE.INC'
END MODULE hspf_scratch_crhac_storage

MODULE hspf_scratch_crhac
   USE hspf_scratch_crhac_storage, ONLY: &
         accnfp => s_crhac_accnfp, &
         acconc => s_crhac_acconc, &
         acconv => s_crhac_acconv, &
         acecnt => s_crhac_acecnt, &
         acf1fp => s_crhac_acf1fp, &
         acf2fp => s_crhac_acf2fp, &
         acfcfp => s_crhac_acfcfp, &
         acfgfp => s_crhac_acfgfp, &
         acflag => s_crhac_acflag, &
         acflx1 => s_crhac_acflx1, &
         acflx2 => s_crhac_acflx2, &
         acflx3 => s_crhac_acflx3, &
         acflxc => s_crhac_acflxc, &
         acflxg => s_crhac_acflxg, &
         acinfl => s_crhac_acinfl, &
         acinfp => s_crhac_acinfp, &
         acname => s_crhac_acname, &
         acparm => s_crhac_acparm, &
         acph => s_crhac_acph, &
         acphfp => s_crhac_acphfp, &
         acstfp => s_crhac_acstfp, &
         acstor => s_crhac_acstor, &
         acwcnt => s_crhac_acwcnt, &
         avdep => s_crhac_avdep, &
         avdfp => s_crhac_avdfp, &
         bflag => s_crhac_bflag, &
         con => s_crhac_con, &
         datim => s_crhac_datim, &
         eovol => s_crhac_eovol, &
         erovol => s_crhac_erovol, &
         htfg => s_crhac_htfg, &
         hydrfg => s_crhac_hydrfg, &
         ivl1 => s_crhac_ivl1, &
         messu => s_crhac_messu, &
         msgfl => s_crhac_msgfl, &
         ncons => s_crhac_ncons, &
         nexits => s_crhac_nexits, &
         ngqual => s_crhac_ngqual, &
         numchm => s_crhac_numchm, &
         numcon => s_crhac_numcon, &
         numgql => s_crhac_numgql, &
         pflag => s_crhac_pflag, &
         rcacix => s_crhac_rcacix, &
         rchno => s_crhac_rchno, &
         sovol => s_crhac_sovol, &
         srovol => s_crhac_srovol, &
         tw => s_crhac_tw, &
         twfp => s_crhac_twfp, &
         uunits => s_crhac_uunits, &
         vol => s_crhac_vol, &
         vols => s_crhac_vols
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         accnfp, acconc, acconv, acecnt, acf1fp, acf2fp, acfcfp, acfgfp, acflag, acflx1, acflx2, &
         acflx3, acflxc, &
         acflxg, acinfl, acinfp, acname, acparm, acph, acphfp, acstfp, acstor, acwcnt, avdep, &
         avdfp, bflag, con, &
         datim, eovol, erovol, htfg, hydrfg, ivl1, messu, msgfl, ncons, nexits, ngqual, numchm, &
         numcon, numgql, &
         pflag, rcacix, rchno, sovol, srovol, tw, twfp, uunits, vol, vols
END MODULE hspf_scratch_crhac
