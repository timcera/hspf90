MODULE hspf_scratch_crhrq_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHRQ_STORAGE.INC'
END MODULE hspf_scratch_crhrq_storage

MODULE hspf_scratch_crhrq
   USE hspf_scratch_crhrq_storage, ONLY: &
         adnhfg => s_crhrq_adnhfg, &
         adpofg => s_crhrq_adpofg, &
         avdep => s_crhrq_avdep, &
         avdepe => s_crhrq_avdepe, &
         avdfp => s_crhrq_avdfp, &
         avvel => s_crhrq_avvel, &
         avvele => s_crhrq_avvele, &
         avvfp => s_crhrq_avvfp, &
         baldox => s_crhrq_baldox, &
         bendox => s_crhrq_bendox, &
         benrfg => s_crhrq_benrfg, &
         bod => s_crhrq_bod, &
         boddox => s_crhrq_boddox, &
         datim => s_crhrq_datim, &
         depcor => s_crhrq_depcor, &
         dox => s_crhrq_dox, &
         htfg => s_crhrq_htfg, &
         hydrfg => s_crhrq_hydrfg, &
         ivl1 => s_crhrq_ivl1, &
         messu => s_crhrq_messu, &
         msgfl => s_crhrq_msgfl, &
         nh3 => s_crhrq_nh3, &
         nh4 => s_crhrq_nh4, &
         nitdox => s_crhrq_nitdox, &
         no2 => s_crhrq_no2, &
         no3 => s_crhrq_no3, &
         nutfg => s_crhrq_nutfg, &
         phfg => s_crhrq_phfg, &
         phydox => s_crhrq_phydox, &
         plkfg => s_crhrq_plkfg, &
         po4 => s_crhrq_po4, &
         rbod => s_crhrq_rbod, &
         rchno => s_crhrq_rchno, &
         rdox => s_crhrq_rdox, &
         readox => s_crhrq_readox, &
         rnh3 => s_crhrq_rnh3, &
         rnh4 => s_crhrq_rnh4, &
         rno2 => s_crhrq_rno2, &
         rno3 => s_crhrq_rno3, &
         rpo4 => s_crhrq_rpo4, &
         rqflid => s_crhrq_rqflid, &
         rrno2 => s_crhrq_rrno2, &
         rrno3 => s_crhrq_rrno3, &
         rrpo4 => s_crhrq_rrpo4, &
         rrtam => s_crhrq_rrtam, &
         rsnh4 => s_crhrq_rsnh4, &
         rspo4 => s_crhrq_rspo4, &
         rtam => s_crhrq_rtam, &
         satdo => s_crhrq_satdo, &
         scrfac => s_crhrq_scrfac, &
         scrmul => s_crhrq_scrmul, &
         scrpm => s_crhrq_scrpm, &
         scrvel => s_crhrq_scrvel, &
         supsat => s_crhrq_supsat, &
         tam => s_crhrq_tam, &
         totdox => s_crhrq_totdox, &
         tw => s_crhrq_tw, &
         twfp => s_crhrq_twfp, &
         uunits => s_crhrq_uunits, &
         vol => s_crhrq_vol, &
         zoodox => s_crhrq_zoodox
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         adnhfg, adpofg, avdep, avdepe, avdfp, avvel, avvele, avvfp, baldox, bendox, benrfg, bod, &
         boddox, datim, &
         depcor, dox, htfg, hydrfg, ivl1, messu, msgfl, nh3, nh4, nitdox, no2, no3, nutfg, phfg, &
         phydox, plkfg, po4, &
         rbod, rchno, rdox, readox, rnh3, rnh4, rno2, rno3, rpo4, rqflid, rrno2, rrno3, rrpo4, &
         rrtam, rsnh4, rspo4, &
         rtam, satdo, scrfac, scrmul, scrpm, scrvel, supsat, tam, totdox, tw, twfp, uunits, vol, &
         zoodox
END MODULE hspf_scratch_crhrq
