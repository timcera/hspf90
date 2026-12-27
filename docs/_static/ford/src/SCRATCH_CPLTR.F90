MODULE hspf_scratch_cpltr_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLTR_STORAGE.INC'
END MODULE hspf_scratch_cpltr_storage

MODULE hspf_scratch_cpltr
   USE hspf_scratch_cpltr_storage, ONLY: &
         atrsfp => s_cpltr_atrsfp, &
         atrsu => s_cpltr_atrsu, &
         bflag => s_cpltr_bflag, &
         datim => s_cpltr_datim, &
         day => s_cpltr_day, &
         delt60 => s_cpltr_delt60, &
         frac => s_cpltr_frac, &
         fracfp => s_cpltr_fracfp, &
         itrsfp => s_cpltr_itrsfp, &
         itrsu => s_cpltr_itrsu, &
         ivl1 => s_cpltr_ivl1, &
         litrs => s_cpltr_litrs, &
         litrsx => s_cpltr_litrsx, &
         lsno => s_cpltr_lsno, &
         ltrsfp => s_cpltr_ltrsfp, &
         ltrsu => s_cpltr_ltrsu, &
         messu => s_cpltr_messu, &
         mon => s_cpltr_mon, &
         msgfl => s_cpltr_msgfl, &
         mst => s_cpltr_mst, &
         mstfp => s_cpltr_mstfp, &
         mstlfg => s_cpltr_mstlfg, &
         ndays => s_cpltr_ndays, &
         nitrfg => s_cpltr_nitrfg, &
         nxtmon => s_cpltr_nxtmon, &
         pestfg => s_cpltr_pestfg, &
         pflag => s_cpltr_pflag, &
         phosfg => s_cpltr_phosfg, &
         potrfp => s_cpltr_potrfp, &
         potrs => s_cpltr_potrs, &
         prec => s_cpltr_prec, &
         precfp => s_cpltr_precfp, &
         sstrfp => s_cpltr_sstrfp, &
         sstrs => s_cpltr_sstrs, &
         strsfp => s_cpltr_strsfp, &
         strsu => s_cpltr_strsu, &
         tottr => s_cpltr_tottr, &
         tracfp => s_cpltr_tracfp, &
         tracid => s_cpltr_tracid, &
         tracnm => s_cpltr_tracnm, &
         traddr => s_cpltr_traddr, &
         traddx => s_cpltr_traddx, &
         tradep => s_cpltr_tradep, &
         tradfg => s_cpltr_tradfg, &
         tradpx => s_cpltr_tradpx, &
         tradwt => s_cpltr_tradwt, &
         tradwx => s_cpltr_tradwx, &
         traffp => s_cpltr_traffp, &
         trafxm => s_cpltr_trafxm, &
         trcfx1 => s_cpltr_trcfx1, &
         trcfx2 => s_cpltr_trcfx2, &
         trcfx3 => s_cpltr_trcfx3, &
         trcfx4 => s_cpltr_trcfx4, &
         trlif => s_cpltr_trlif, &
         trst1 => s_cpltr_trst1, &
         trsu => s_cpltr_trsu, &
         trsufp => s_cpltr_trsufp, &
         trwcnt => s_cpltr_trwcnt, &
         tstrfp => s_cpltr_tstrfp, &
         tstrs => s_cpltr_tstrs, &
         utrsfp => s_cpltr_utrsfp, &
         utrsu => s_cpltr_utrsu, &
         uunits => s_cpltr_uunits
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         atrsfp, atrsu, bflag, datim, day, delt60, frac, fracfp, itrsfp, itrsu, ivl1, litrs, &
         litrsx, lsno, ltrsfp, &
         ltrsu, messu, mon, msgfl, mst, mstfp, mstlfg, ndays, nitrfg, nxtmon, pestfg, pflag, &
         phosfg, potrfp, potrs, &
         prec, precfp, sstrfp, sstrs, strsfp, strsu, tottr, tracfp, tracid, tracnm, traddr, &
         traddx, tradep, tradfg, &
         tradpx, tradwt, tradwx, traffp, trafxm, trcfx1, trcfx2, trcfx3, trcfx4, trlif, trst1, &
         trsu, trsufp, trwcnt, &
         tstrfp, tstrs, utrsfp, utrsu, uunits
END MODULE hspf_scratch_cpltr
