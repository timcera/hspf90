MODULE hspf_scratch_crhpl_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHPL_STORAGE.INC'
END MODULE hspf_scratch_crhpl_storage

MODULE hspf_scratch_crhpl
   USE hspf_scratch_crhpl_storage, ONLY: &
         adnhfg => s_crhpl_adnhfg, adpofg => s_crhpl_adpofg, aldh => s_crhpl_aldh, aldl => s_crhpl_aldl, &
         alnpr => s_crhpl_alnpr, alr20 => s_crhpl_alr20, amrfg => s_crhpl_amrfg, anaer => s_crhpl_anaer, &
         avdepe => s_crhpl_avdepe, avvele => s_crhpl_avvele, baclfp => s_crhpl_baclfp, baco2 => s_crhpl_baco2, &
         bafp => s_crhpl_bafp, balbod => s_crhpl_balbod, balcla => s_crhpl_balcla, baldep => s_crhpl_baldep, &
         baldox => s_crhpl_baldox, balfg => s_crhpl_balfg, balno3 => s_crhpl_balno3, balorc => s_crhpl_balorc, &
         balorn => s_crhpl_balorn, balorp => s_crhpl_balorp, balpo4 => s_crhpl_balpo4, balr20 => s_crhpl_balr20, &
         baltam => s_crhpl_baltam, balvel => s_crhpl_balvel, benal => s_crhpl_benal, bendox => s_crhpl_bendox, &
         bfixfg => s_crhpl_bfixfg, bflag => s_crhpl_bflag, binv => s_crhpl_binv, binvfg => s_crhpl_binvfg, &
         binvfp => s_crhpl_binvfp, binvm => s_crhpl_binvm, bnpfg => s_crhpl_bnpfg, bnrbod => s_crhpl_bnrbod, &
         bnrpo4 => s_crhpl_bnrpo4, bnrtam => s_crhpl_bnrtam, bod => s_crhpl_bod, boddox => s_crhpl_boddox, &
         bodno3 => s_crhpl_bodno3, bodpo4 => s_crhpl_bodpo4, bodtam => s_crhpl_bodtam, bpcntc => s_crhpl_bpcntc, &
         campr => s_crhpl_campr, cfbalg => s_crhpl_cfbalg, cfbalr => s_crhpl_cfbalr, cfsaex => s_crhpl_cfsaex, &
         cktrb1 => s_crhpl_cktrb1, cktrb2 => s_crhpl_cktrb2, claldh => s_crhpl_claldh, cmingr => s_crhpl_cmingr, &
         cmmbi => s_crhpl_cmmbi, cmmd1 => s_crhpl_cmmd1, cmmd2 => s_crhpl_cmmd2, cmmlt => s_crhpl_cmmlt, &
         cmmn => s_crhpl_cmmn, cmmnb => s_crhpl_cmmnb, cmmnp => s_crhpl_cmmnp, cmmp => s_crhpl_cmmp, &
         cmmpb => s_crhpl_cmmpb, cmmv => s_crhpl_cmmv, co2 => s_crhpl_co2, cremvl => s_crhpl_cremvl, &
         cslit => s_crhpl_cslit, cslof1 => s_crhpl_cslof1, cslof2 => s_crhpl_cslof2, ctrbq1 => s_crhpl_ctrbq1, &
         ctrbq2 => s_crhpl_ctrbq2, cvbc => s_crhpl_cvbc, cvbcl => s_crhpl_cvbcl, cvbn => s_crhpl_cvbn, &
         cvbo => s_crhpl_cvbo, cvbp => s_crhpl_cvbp, cvbpc => s_crhpl_cvbpc, cvbpn => s_crhpl_cvbpn, &
         cvnrbo => s_crhpl_cvnrbo, cvpb => s_crhpl_cvpb, datim => s_crhpl_datim, day => s_crhpl_day, &
         dayfg => s_crhpl_dayfg, decbod => s_crhpl_decbod, decfg => s_crhpl_decfg, delt => s_crhpl_delt, &
         delt60 => s_crhpl_delt60, delts => s_crhpl_delts, denbod => s_crhpl_denbod, denno3 => s_crhpl_denno3, &
         depcor => s_crhpl_depcor, dox => s_crhpl_dox, dthphy => s_crhpl_dthphy, dthtba => s_crhpl_dthtba, &
         dthzoo => s_crhpl_dthzoo, eovol => s_crhpl_eovol, erovol => s_crhpl_erovol, extb => s_crhpl_extb, &
         flxbal => s_crhpl_flxbal, fravl => s_crhpl_fravl, frrif => s_crhpl_frrif, grophy => s_crhpl_grophy, &
         grores => s_crhpl_grores, grotba => s_crhpl_grotba, grozoo => s_crhpl_grozoo, htfg => s_crhpl_htfg, &
         hydrfg => s_crhpl_hydrfg, ibod => s_crhpl_ibod, ino2 => s_crhpl_ino2, ino3 => s_crhpl_ino3, &
         iocfp => s_crhpl_iocfp, ionfp => s_crhpl_ionfp, iopfp => s_crhpl_iopfp, iorc => s_crhpl_iorc, &
         iorn => s_crhpl_iorn, iorp => s_crhpl_iorp, iphyto => s_crhpl_iphyto, ipo4 => s_crhpl_ipo4, &
         ipyfp => s_crhpl_ipyfp, isnh4 => s_crhpl_isnh4, ispo4 => s_crhpl_ispo4, itam => s_crhpl_itam, &
         itorc => s_crhpl_itorc, itorn => s_crhpl_itorn, itorp => s_crhpl_itorp, itotn => s_crhpl_itotn, &
         itotp => s_crhpl_itotp, ivl1 => s_crhpl_ivl1, izfp => s_crhpl_izfp, izoo => s_crhpl_izoo, &
         limbal => s_crhpl_limbal, limphy => s_crhpl_limphy, litsed => s_crhpl_litsed, lmingr => s_crhpl_lmingr, &
         malgr => s_crhpl_malgr, mbal => s_crhpl_mbal, mbalgr => s_crhpl_mbalgr, messu => s_crhpl_messu, &
         minbal => s_crhpl_minbal, mon => s_crhpl_mon, msgfl => s_crhpl_msgfl, mxstay => s_crhpl_mxstay, &
         mzoeat => s_crhpl_mzoeat, naldh => s_crhpl_naldh, ndays => s_crhpl_ndays, nexits => s_crhpl_nexits, &
         nh3 => s_crhpl_nh3, nh4 => s_crhpl_nh4, nitdox => s_crhpl_nitdox, nitno3 => s_crhpl_nitno3, &
         nittam => s_crhpl_nittam, nmaxfx => s_crhpl_nmaxfx, nminc => s_crhpl_nminc, nmingr => s_crhpl_nmingr, &
         no2 => s_crhpl_no2, no2fg => s_crhpl_no2fg, no3 => s_crhpl_no3, nonref => s_crhpl_nonref, &
         nsfg => s_crhpl_nsfg, nuadep => s_crhpl_nuadep, numbal => s_crhpl_numbal, nxtmon => s_crhpl_nxtmon, &
         obod => s_crhpl_obod, ono2 => s_crhpl_ono2, ono3 => s_crhpl_ono3, oorc => s_crhpl_oorc, &
         oorn => s_crhpl_oorn, oorp => s_crhpl_oorp, ophyt => s_crhpl_ophyt, opo4 => s_crhpl_opo4, &
         orc => s_crhpl_orc, oref => s_crhpl_oref, orn => s_crhpl_orn, orp => s_crhpl_orp, osnh4 => s_crhpl_osnh4, &
         ospo4 => s_crhpl_ospo4, otam => s_crhpl_otam, otorc => s_crhpl_otorc, otorn => s_crhpl_otorn, &
         otorp => s_crhpl_otorp, ototn => s_crhpl_ototn, ototp => s_crhpl_ototp, oxald => s_crhpl_oxald, &
         oxzd => s_crhpl_oxzd, ozoo => s_crhpl_ozoo, paldh => s_crhpl_paldh, paradf => s_crhpl_paradf, &
         pflag => s_crhpl_pflag, phfg => s_crhpl_phfg, phfxad => s_crhpl_phfxad, phfxfg => s_crhpl_phfxfg, &
         phmxfx => s_crhpl_phmxfx, phval => s_crhpl_phval, phybod => s_crhpl_phybod, phycla => s_crhpl_phycla, &
         phydox => s_crhpl_phydox, phyfg => s_crhpl_phyfg, phyno3 => s_crhpl_phyno3, phyorc => s_crhpl_phyorc, &
         phyorn => s_crhpl_phyorn, phyorp => s_crhpl_phyorp, phypo4 => s_crhpl_phypo4, physet => s_crhpl_physet, &
         phytam => s_crhpl_phytam, phyto => s_crhpl_phyto, pkc10x => s_crhpl_pkc10x, pkcf1 => s_crhpl_pkcf1, &
         pkcf10 => s_crhpl_pkcf10, pkcf1x => s_crhpl_pkcf1x, pkcf2 => s_crhpl_pkcf2, pkcf2x => s_crhpl_pkcf2x, &
         pkcf3 => s_crhpl_pkcf3, pkcf4 => s_crhpl_pkcf4, pkcf5 => s_crhpl_pkcf5, pkcf5x => s_crhpl_pkcf5x, &
         pkcf6 => s_crhpl_pkcf6, pkcf6x => s_crhpl_pkcf6x, pkcf7 => s_crhpl_pkcf7, pkcf7x => s_crhpl_pkcf7x, &
         pkcf8 => s_crhpl_pkcf8, pkcf8x => s_crhpl_pkcf8x, pkcf9 => s_crhpl_pkcf9, pkcf9x => s_crhpl_pkcf9x, &
         pkecnt => s_crhpl_pkecnt, pkfg => s_crhpl_pkfg, pkif => s_crhpl_pkif, pkpm1 => s_crhpl_pkpm1, &
         pkpm10 => s_crhpl_pkpm10, pkpm11 => s_crhpl_pkpm11, pkpm12 => s_crhpl_pkpm12, pkpm2 => s_crhpl_pkpm2, &
         pkpm3 => s_crhpl_pkpm3, pkpm4 => s_crhpl_pkpm4, pkpm5 => s_crhpl_pkpm5, pkpm6 => s_crhpl_pkpm6, &
         pkpm7 => s_crhpl_pkpm7, pkpm8 => s_crhpl_pkpm8, pkpm9 => s_crhpl_pkpm9, pkst1 => s_crhpl_pkst1, &
         pkst2 => s_crhpl_pkst2, pkst3 => s_crhpl_pkst3, pkst3x => s_crhpl_pkst3x, pkst4 => s_crhpl_pkst4, &
         pkst4x => s_crhpl_pkst4x, placfp => s_crhpl_placfp, placnm => s_crhpl_placnm, pladdr => s_crhpl_pladdr, &
         pladdx => s_crhpl_pladdx, pladep => s_crhpl_pladep, pladfg => s_crhpl_pladfg, pladpx => s_crhpl_pladpx, &
         pladwt => s_crhpl_pladwt, pladwx => s_crhpl_pladwx, plaffp => s_crhpl_plaffp, plafxm => s_crhpl_plafxm, &
         plkfg => s_crhpl_plkfg, pmingr => s_crhpl_pmingr, po4 => s_crhpl_po4, po4fg => s_crhpl_po4fg, &
         potbod => s_crhpl_potbod, prec => s_crhpl_prec, precfp => s_crhpl_precfp, pyclfp => s_crhpl_pyclfp, &
         pyco2 => s_crhpl_pyco2, pyfp => s_crhpl_pyfp, ratclp => s_crhpl_ratclp, rchno => s_crhpl_rchno, &
         rcpkfp => s_crhpl_rcpkfp, rctpkx => s_crhpl_rctpkx, readox => s_crhpl_readox, refset => s_crhpl_refset, &
         rifcq1 => s_crhpl_rifcq1, rifcq2 => s_crhpl_rifcq2, rifcq3 => s_crhpl_rifcq3, rifdep => s_crhpl_rifdep, &
         rifvel => s_crhpl_rifvel, ro => s_crhpl_ro, robod => s_crhpl_robod, rono2 => s_crhpl_rono2, &
         rono3 => s_crhpl_rono3, roorc => s_crhpl_roorc, roorn => s_crhpl_roorn, roorp => s_crhpl_roorp, &
         rophyt => s_crhpl_rophyt, ropo4 => s_crhpl_ropo4, rosnh4 => s_crhpl_rosnh4, rospo4 => s_crhpl_rospo4, &
         rotam => s_crhpl_rotam, rotorc => s_crhpl_rotorc, rotorn => s_crhpl_rotorn, rotorp => s_crhpl_rotorp, &
         rototn => s_crhpl_rototn, rototp => s_crhpl_rototp, rozoo => s_crhpl_rozoo, rsnh4 => s_crhpl_rsnh4, &
         rspo4 => s_crhpl_rspo4, safp => s_crhpl_safp, sarea => s_crhpl_sarea, sdltfg => s_crhpl_sdltfg, &
         sedfg => s_crhpl_sedfg, seed => s_crhpl_seed, snkbod => s_crhpl_snkbod, snkorc => s_crhpl_snkorc, &
         snkorn => s_crhpl_snkorn, snkorp => s_crhpl_snkorp, snkphy => s_crhpl_snkphy, solfp => s_crhpl_solfp, &
         solrad => s_crhpl_solrad, sovol => s_crhpl_sovol, srovol => s_crhpl_srovol, ssed => s_crhpl_ssed, &
         ssedfp => s_crhpl_ssedfp, stcor => s_crhpl_stcor, talgrh => s_crhpl_talgrh, talgrl => s_crhpl_talgrl, &
         talgrm => s_crhpl_talgrm, tam => s_crhpl_tam, tamfg => s_crhpl_tamfg, tbalfp => s_crhpl_tbalfp, &
         tbenal => s_crhpl_tbenal, tcbalg => s_crhpl_tcbalg, tcbalr => s_crhpl_tcbalr, tcgraz => s_crhpl_tcgraz, &
         tczfil => s_crhpl_tczfil, tczres => s_crhpl_tczres, tn => s_crhpl_tn, torc => s_crhpl_torc, &
         torn => s_crhpl_torn, torp => s_crhpl_torp, totbod => s_crhpl_totbod, totdox => s_crhpl_totdox, &
         totno3 => s_crhpl_totno3, totorc => s_crhpl_totorc, totorn => s_crhpl_totorn, totorp => s_crhpl_totorp, &
         totphy => s_crhpl_totphy, totpo4 => s_crhpl_totpo4, tottam => s_crhpl_tottam, tottba => s_crhpl_tottba, &
         totzoo => s_crhpl_totzoo, tp => s_crhpl_tp, tpkc1x => s_crhpl_tpkc1x, tpkc2x => s_crhpl_tpkc2x, &
         tpkc7x => s_crhpl_tpkc7x, tpkcf1 => s_crhpl_tpkcf1, tpkcf2 => s_crhpl_tpkcf2, tpkcf7 => s_crhpl_tpkcf7, &
         tpkif => s_crhpl_tpkif, tw => s_crhpl_tw, uunits => s_crhpl_uunits, vol => s_crhpl_vol, &
         volnh3 => s_crhpl_volnh3, vols => s_crhpl_vols, zd => s_crhpl_zd, zexdel => s_crhpl_zexdel, &
         zfil20 => s_crhpl_zfil20, zfood => s_crhpl_zfood, zfp => s_crhpl_zfp, zoco2 => s_crhpl_zoco2, &
         zomass => s_crhpl_zomass, zoo => s_crhpl_zoo, zoobod => s_crhpl_zoobod, zoodox => s_crhpl_zoodox, &
         zoofg => s_crhpl_zoofg, zoono3 => s_crhpl_zoono3, zooorc => s_crhpl_zooorc, zooorn => s_crhpl_zooorn, &
         zooorp => s_crhpl_zooorp, zoophy => s_crhpl_zoophy, zoopo4 => s_crhpl_zoopo4, zootam => s_crhpl_zootam, &
         zres20 => s_crhpl_zres20
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         adnhfg, adpofg, aldh, aldl, alnpr, alr20, amrfg, anaer, avdepe, avvele, baclfp, baco2, &
         bafp, balbod, &
         balcla, baldep, baldox, balfg, balno3, balorc, balorn, balorp, balpo4, balr20, baltam, &
         balvel, benal, &
         bendox, bfixfg, bflag, binv, binvfg, binvfp, binvm, bnpfg, bnrbod, bnrpo4, bnrtam, bod, &
         boddox, bodno3, &
         bodpo4, bodtam, bpcntc, campr, cfbalg, cfbalr, cfsaex, cktrb1, cktrb2, claldh, cmingr, &
         cmmbi, cmmd1, cmmd2, &
         cmmlt, cmmn, cmmnb, cmmnp, cmmp, cmmpb, cmmv, co2, cremvl, cslit, cslof1, cslof2, ctrbq1&
         , ctrbq2, cvbc, &
         cvbcl, cvbn, cvbo, cvbp, cvbpc, cvbpn, cvnrbo, cvpb, datim, day, dayfg, decbod, decfg, &
         delt, delt60, delts, &
         denbod, denno3, depcor, dox, dthphy, dthtba, dthzoo, eovol, erovol, extb, flxbal, fravl, &
         frrif, grophy, &
         grores, grotba, grozoo, htfg, hydrfg, ibod, ino2, ino3, iocfp, ionfp, iopfp, iorc, iorn, &
         iorp, iphyto, &
         ipo4, ipyfp, isnh4, ispo4, itam, itorc, itorn, itorp, itotn, itotp, ivl1, izfp, izoo, &
         limbal, limphy, &
         litsed, lmingr, malgr, mbal, mbalgr, messu, minbal, mon, msgfl, mxstay, mzoeat, naldh, &
         ndays, nexits, nh3, &
         nh4, nitdox, nitno3, nittam, nmaxfx, nminc, nmingr, no2, no2fg, no3, nonref, nsfg, &
         nuadep, numbal, nxtmon, &
         obod, ono2, ono3, oorc, oorn, oorp, ophyt, opo4, orc, oref, orn, orp, osnh4, ospo4, otam&
         , otorc, otorn, &
         otorp, ototn, ototp, oxald, oxzd, ozoo, paldh, paradf, pflag, phfg, phfxad, phfxfg, &
         phmxfx, phval, phybod, &
         phycla, phydox, phyfg, phyno3, phyorc, phyorn, phyorp, phypo4, physet, phytam, phyto, &
         pkc10x, pkcf1, &
         pkcf10, pkcf1x, pkcf2, pkcf2x, pkcf3, pkcf4, pkcf5, pkcf5x, pkcf6, pkcf6x, pkcf7, pkcf7x&
         , pkcf8, pkcf8x, &
         pkcf9, pkcf9x, pkecnt, pkfg, pkif, pkpm1, pkpm10, pkpm11, pkpm12, pkpm2, pkpm3, pkpm4, &
         pkpm5, pkpm6, pkpm7, &
         pkpm8, pkpm9, pkst1, pkst2, pkst3, pkst3x, pkst4, pkst4x, placfp, placnm, pladdr, pladdx&
         , pladep, pladfg, &
         pladpx, pladwt, pladwx, plaffp, plafxm, plkfg, pmingr, po4, po4fg, potbod, prec, precfp, &
         pyclfp, pyco2, &
         pyfp, ratclp, rchno, rcpkfp, rctpkx, readox, refset, rifcq1, rifcq2, rifcq3, rifdep, &
         rifvel, ro, robod, &
         rono2, rono3, roorc, roorn, roorp, rophyt, ropo4, rosnh4, rospo4, rotam, rotorc, rotorn, &
         rotorp, rototn, &
         rototp, rozoo, rsnh4, rspo4, safp, sarea, sdltfg, sedfg, seed, snkbod, snkorc, snkorn, &
         snkorp, snkphy, &
         solfp, solrad, sovol, srovol, ssed, ssedfp, stcor, talgrh, talgrl, talgrm, tam, tamfg, &
         tbalfp, tbenal, &
         tcbalg, tcbalr, tcgraz, tczfil, tczres, tn, torc, torn, torp, totbod, totdox, totno3, &
         totorc, totorn, &
         totorp, totphy, totpo4, tottam, tottba, totzoo, tp, tpkc1x, tpkc2x, tpkc7x, tpkcf1, &
         tpkcf2, tpkcf7, tpkif, &
         tw, uunits, vol, volnh3, vols, zd, zexdel, zfil20, zfood, zfp, zoco2, zomass, zoo, &
         zoobod, zoodox, zoofg, &
         zoono3, zooorc, zooorn, zooorp, zoophy, zoopo4, zootam, zres20
END MODULE hspf_scratch_crhpl
