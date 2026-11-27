MODULE hspf_scratch_cbmpr
   USE hspf_scratch_state, ONLY: &
         acif => s_cbmpr_acif, &
         aciffg => s_cbmpr_aciffg, &
         acifrc => s_cbmpr_acifrc, &
         acifrm => s_cbmpr_acifrm, &
         acof => s_cbmpr_acof, &
         acrf => s_cbmpr_acrf, &
         asvec => s_cbmpr_asvec, &
         bflag => s_cbmpr_bflag, &
         bivl => s_cbmpr_bivl, &
         bivlno => s_cbmpr_bivlno, &
         bmpbfg => s_cbmpr_bmpbfg, &
         bmpid => s_cbmpr_bmpid, &
         bmpno => s_cbmpr_bmpno, &
         bmppfg => s_cbmpr_bmppfg, &
         bmptyp => &
         & s_cbmpr_bmptyp, &
         bunit => s_cbmpr_bunit, &
         byrend => s_cbmpr_byrend, &
         civlfp => s_cbmpr_civlfp, &
         civol => s_cbmpr_civol, &
         cnif => s_cbmpr_cnif, &
         cnof => s_cbmpr_cnof, &
         cnrf => s_cbmpr_cnrf, &
         conffg => s_cbmpr_conffg, &
         confrc => s_cbmpr_confrc, &
         confrm => s_cbmpr_confrm, &
         conid => &
         & s_cbmpr_conid, &
         cqtyid => s_cbmpr_cqtyid, &
         crmvfp => s_cbmpr_crmvfp, &
         crmvol => s_cbmpr_crmvol, &
         crovfp => s_cbmpr_crovfp, &
         crovol => s_cbmpr_crovol, &
         datim => s_cbmpr_datim, &
         day => s_cbmpr_day, &
         dayfg => s_cbmpr_dayfg, &
         delt => s_cbmpr_delt, &
         dnufrc => s_cbmpr_dnufrc, &
         dnufrm => s_cbmpr_dnufrm, &
         dnuif => s_cbmpr_dnuif, &
         dnuof => s_cbmpr_dnuof, &
         dnurf => s_cbmpr_dnurf, &
         duma => s_cbmpr_duma, &
         dumbmp => s_cbmpr_dumbmp, &
         ebyrfg => s_cbmpr_ebyrfg, &
         edayfg => s_cbmpr_edayfg, &
         emonfg => &
         & s_cbmpr_emonfg, &
         epyrfg => s_cbmpr_epyrfg, &
         gqdfrc => s_cbmpr_gqdfrc, &
         gqdfrm => s_cbmpr_gqdfrm, &
         gqdif => s_cbmpr_gqdif, &
         gqdof => s_cbmpr_gqdof, &
         gqdrf => s_cbmpr_gqdrf, &
         gqffg => s_cbmpr_gqffg, &
         gqid => s_cbmpr_gqid, &
         gqsfrc => s_cbmpr_gqsfrc, &
         gqsfrm => s_cbmpr_gqsfrm, &
         gqsif => s_cbmpr_gqsif, &
         gqsof => s_cbmpr_gqsof, &
         gqsrf => s_cbmpr_gqsrf, &
         gqtyid => s_cbmpr_gqtyid, &
         hr => s_cbmpr_hr, &
         hrfg => s_cbmpr_hrfg, &
         htffg => s_cbmpr_htffg, &
         htfrc => s_cbmpr_htfrc, &
         htfrm => s_cbmpr_htfrm, &
         htif => s_cbmpr_htif, &
         htof => s_cbmpr_htof, &
         htrf => s_cbmpr_htrf, &
         hyif => s_cbmpr_hyif, &
         hyifc => s_cbmpr_hyifc, &
         hyof => s_cbmpr_hyof, &
         hyofc => s_cbmpr_hyofc, &
         hyrf => s_cbmpr_hyrf, &
         hyrfc => s_cbmpr_hyrfc, &
         iacid => s_cbmpr_iacid, &
         iacidx => s_cbmpr_iacidx, &
         icnfp => &
         & s_cbmpr_icnfp, &
         icon => s_cbmpr_icon, &
         idnut => s_cbmpr_idnut, &
         idnutx => s_cbmpr_idnutx, &
         idqal => &
         & s_cbmpr_idqal, &
         idqfp => s_cbmpr_idqfp, &
         iheat => s_cbmpr_iheat, &
         ihtfp => s_cbmpr_ihtfp, &
         iox => &
         & s_cbmpr_iox, &
         ioxfp => s_cbmpr_ioxfp, &
         iph => s_cbmpr_iph, &
         iphfp => s_cbmpr_iphfp, &
         iplk => &
         & s_cbmpr_iplk, &
         iplkfp => s_cbmpr_iplkfp, &
         ised => s_cbmpr_ised, &
         isedfp => s_cbmpr_isedfp, &
         isnut => s_cbmpr_isnut, &
         isnutx => s_cbmpr_isnutx, &
         isqal => s_cbmpr_isqal, &
         isqfp => &
         & s_cbmpr_isqfp, &
         iunits => s_cbmpr_iunits, &
         ivl => s_cbmpr_ivl, &
         ivl1 => s_cbmpr_ivl1, &
         ivol => s_cbmpr_ivol, &
         ivolfp => s_cbmpr_ivolfp, &
         messu => s_cbmpr_messu, &
         min => s_cbmpr_min, &
         mon => s_cbmpr_mon, &
         msgfl => s_cbmpr_msgfl, &
         nacid => s_cbmpr_nacid, &
         ncats => s_cbmpr_ncats, &
         ncons => s_cbmpr_ncons, &
         nday => s_cbmpr_nday, &
         ndays => s_cbmpr_ndays, &
         ngqual => &
         & s_cbmpr_ngqual, &
         nutffg => s_cbmpr_nutffg, &
         nxtmon => s_cbmpr_nxtmon, &
         ounits => &
         & s_cbmpr_ounits, &
         oxffg => s_cbmpr_oxffg, &
         oxfrc => s_cbmpr_oxfrc, &
         oxfrm => s_cbmpr_oxfrm, &
         oxif => s_cbmpr_oxif, &
         oxof => s_cbmpr_oxof, &
         oxrf => s_cbmpr_oxrf, &
         pflag => s_cbmpr_pflag, &
         phffg => s_cbmpr_phffg, &
         phfrc => s_cbmpr_phfrc, &
         phfrm => s_cbmpr_phfrm, &
         phif => s_cbmpr_phif, &
         phof => s_cbmpr_phof, &
         phrf => s_cbmpr_phrf, &
         pivl => s_cbmpr_pivl, &
         pivlno => s_cbmpr_pivlno, &
         pkif => s_cbmpr_pkif, &
         pkof => s_cbmpr_pkof, &
         pkrf => s_cbmpr_pkrf, &
         plkffg => s_cbmpr_plkffg, &
         plkfrc => s_cbmpr_plkfrc, &
         plkfrm => s_cbmpr_plkfrm, &
         punit => s_cbmpr_punit, &
         pyrend => &
         & s_cbmpr_pyrend, &
         rcacix => s_cbmpr_rcacix, &
         rccnfp => s_cbmpr_rccnfp, &
         rccvfp => &
         & s_cbmpr_rccvfp, &
         rcdnux => s_cbmpr_rcdnux, &
         rcdqfp => s_cbmpr_rcdqfp, &
         rchtfp => &
         & s_cbmpr_rchtfp, &
         rcoxfp => s_cbmpr_rcoxfp, &
         rcphfp => s_cbmpr_rcphfp, &
         rcpkfp => &
         & s_cbmpr_rcpkfp, &
         rcsdfp => s_cbmpr_rcsdfp, &
         rcsnux => s_cbmpr_rcsnux, &
         rcsqfp => &
         & s_cbmpr_rcsqfp, &
         rcvolx => s_cbmpr_rcvolx, &
         rmacid => s_cbmpr_rmacid, &
         rmacix => &
         & s_cbmpr_rmacix, &
         rmcnfp => s_cbmpr_rmcnfp, &
         rmcon => s_cbmpr_rmcon, &
         rmdnut => &
         & s_cbmpr_rmdnut, &
         rmdnux => s_cbmpr_rmdnux, &
         rmdqal => s_cbmpr_rmdqal, &
         rmdqfp => &
         & s_cbmpr_rmdqfp, &
         rmheat => s_cbmpr_rmheat, &
         rmhtfp => s_cbmpr_rmhtfp, &
         rmox => &
         & s_cbmpr_rmox, &
         rmoxfp => s_cbmpr_rmoxfp, &
         rmph => s_cbmpr_rmph, &
         rmphfp => s_cbmpr_rmphfp, &
         rmplk => s_cbmpr_rmplk, &
         rmplkx => s_cbmpr_rmplkx, &
         rmsdfp => s_cbmpr_rmsdfp, &
         rmsed => &
         & s_cbmpr_rmsed, &
         rmsnut => s_cbmpr_rmsnut, &
         rmsnux => s_cbmpr_rmsnux, &
         rmsqal => &
         & s_cbmpr_rmsqal, &
         rmsqfp => s_cbmpr_rmsqfp, &
         rmvfp => s_cbmpr_rmvfp, &
         rmvol => s_cbmpr_rmvol, &
         roacid => s_cbmpr_roacid, &
         roacix => s_cbmpr_roacix, &
         rocnfp => s_cbmpr_rocnfp, &
         rocon => s_cbmpr_rocon, &
         rodnut => s_cbmpr_rodnut, &
         rodnux => s_cbmpr_rodnux, &
         rodqal => &
         & s_cbmpr_rodqal, &
         rodqfp => s_cbmpr_rodqfp, &
         roheat => s_cbmpr_roheat, &
         rohtfp => &
         & s_cbmpr_rohtfp, &
         roox => s_cbmpr_roox, &
         rooxfp => s_cbmpr_rooxfp, &
         roph => s_cbmpr_roph, &
         rophfp => s_cbmpr_rophfp, &
         roplk => s_cbmpr_roplk, &
         roplkx => s_cbmpr_roplkx, &
         rosdfp => s_cbmpr_rosdfp, &
         rosed => s_cbmpr_rosed, &
         rosnut => s_cbmpr_rosnut, &
         rosnux => s_cbmpr_rosnux, &
         rosqal => s_cbmpr_rosqal, &
         rosqfp => s_cbmpr_rosqfp, &
         rovfp => s_cbmpr_rovfp, &
         rovol => s_cbmpr_rovol, &
         sdif => s_cbmpr_sdif, &
         sdof => &
         & s_cbmpr_sdof, &
         sdrf => s_cbmpr_sdrf, &
         sedffg => s_cbmpr_sedffg, &
         sedfrc => s_cbmpr_sedfrc, &
         sedfrm => s_cbmpr_sedfrm, &
         snufrc => s_cbmpr_snufrc, &
         snufrm => s_cbmpr_snufrm, &
         snuif => s_cbmpr_snuif, &
         snuof => s_cbmpr_snuof, &
         snurf => s_cbmpr_snurf, &
         spafp => &
         & s_cbmpr_spafp, &
         spaknd => s_cbmpr_spaknd, &
         spivl => s_cbmpr_spivl, &
         spnund => s_cbmpr_spnund, &
         spopno => s_cbmpr_spopno, &
         spout => s_cbmpr_spout, &
         stfg => s_cbmpr_stfg, &
         timfg => &
         & s_cbmpr_timfg, &
         unit => s_cbmpr_unit, &
         uunits => s_cbmpr_uunits, &
         volffg => &
         &s_cbmpr_volffg, &
         volfrc => s_cbmpr_volfrc, &
         volfrm => s_cbmpr_volfrm, &
         yr => s_cbmpr_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: acif, aciffg, acifrc, acifrm, acof, acrf, asvec, bflag, bivl, bivlno, bmpbfg, bmpid, &
         bmpno, &
         bmppfg, bmptyp, bunit, byrend, civlfp, civol, cnif, cnof, cnrf, conffg, confrc, confrm, &
         conid, &
         cqtyid, crmvfp, crmvol, crovfp, crovol, datim, day, dayfg, delt, dnufrc, dnufrm, dnuif, &
         dnuof, dnurf&
         , duma, dumbmp, ebyrfg, edayfg, emonfg, epyrfg, gqdfrc, gqdfrm, gqdif, gqdof, gqdrf, gqffg&
         , gqid, &
         gqsfrc, gqsfrm, gqsif, gqsof, gqsrf, gqtyid, hr, hrfg, htffg, htfrc, htfrm, htif, htof, &
         htrf, hyif, &
         hyifc, hyof, hyofc, hyrf, hyrfc, iacid, iacidx, icnfp, icon, idnut, idnutx, idqal, idqfp, &
         iheat, &
         ihtfp, iox, ioxfp, iph, iphfp, iplk, iplkfp, ised, isedfp, isnut, isnutx, isqal, isqfp, &
         iunits, ivl, &
         ivl1, ivol, ivolfp, messu, min, mon, msgfl, nacid, ncats, ncons, nday, ndays, ngqual, &
         nutffg, nxtmon&
         , ounits, oxffg, oxfrc, oxfrm, oxif, oxof, oxrf, pflag, phffg, phfrc, phfrm, phif, phof, &
         phrf, pivl, &
         pivlno, pkif, pkof, pkrf, plkffg, plkfrc, plkfrm, punit, pyrend, rcacix, rccnfp, rccvfp, &
         rcdnux, &
         rcdqfp, rchtfp, rcoxfp, rcphfp, rcpkfp, rcsdfp, rcsnux, rcsqfp, rcvolx, rmacid, rmacix, &
         rmcnfp, &
         rmcon, rmdnut, rmdnux, rmdqal, rmdqfp, rmheat, rmhtfp, rmox, rmoxfp, rmph, rmphfp, rmplk, &
         rmplkx, &
         rmsdfp, rmsed, rmsnut, rmsnux, rmsqal, rmsqfp, rmvfp, rmvol, roacid, roacix, rocnfp, rocon&
         , rodnut, &
         rodnux, rodqal, rodqfp, roheat, rohtfp, roox, rooxfp, roph, rophfp, roplk, roplkx, rosdfp, &
         rosed, &
         rosnut, rosnux, rosqal, rosqfp, rovfp, rovol, sdif, sdof, sdrf, sedffg, sedfrc, sedfrm, &
         snufrc, &
         snufrm, snuif, snuof, snurf, spafp, spaknd, spivl, spnund, spopno, spout, stfg, timfg, &
         unit, uunits, &
         volffg, volfrc, volfrm, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cbmpr
