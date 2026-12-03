   ! CBMPR.INC
   INTEGER :: s_cbmpr_bmpid(5), s_cbmpr_bmptyp, s_cbmpr_ncons, s_cbmpr_ngqual, s_cbmpr_ncats, &
         s_cbmpr_nacid, s_cbmpr_pflag(10), s_cbmpr_bflag(10), s_cbmpr_pivl, s_cbmpr_bivl, &
         s_cbmpr_pyrend, s_cbmpr_byrend, s_cbmpr_bmppfg, s_cbmpr_bmpbfg, s_cbmpr_messu, &
         s_cbmpr_msgfl, s_cbmpr_bmpno, s_cbmpr_duma(2), s_cbmpr_uunits, s_cbmpr_iunits, &
         s_cbmpr_ounits, s_cbmpr_punit(2), s_cbmpr_bunit(2), s_cbmpr_nday(12), s_cbmpr_ndays, &
         s_cbmpr_hrfg, s_cbmpr_dayfg, s_cbmpr_stfg, s_cbmpr_edayfg, s_cbmpr_emonfg, s_cbmpr_epyrfg,  &
         s_cbmpr_ebyrfg, s_cbmpr_yr, s_cbmpr_mon, s_cbmpr_day, s_cbmpr_hr, s_cbmpr_min, &
         s_cbmpr_ivl, s_cbmpr_ivl1, s_cbmpr_pivlno, s_cbmpr_bivlno, s_cbmpr_nxtmon, s_cbmpr_spafp, &
         s_cbmpr_spaknd, s_cbmpr_spivl, s_cbmpr_spopno, s_cbmpr_spout, s_cbmpr_spnund, &
         s_cbmpr_ivolfp, s_cbmpr_rcvolx, s_cbmpr_civlfp(mxcat), s_cbmpr_rccvfp(mxcat), &
         s_cbmpr_volffg, s_cbmpr_rovfp, s_cbmpr_crovfp(mxcat), s_cbmpr_rmvfp, &
         s_cbmpr_crmvfp(mxcat), s_cbmpr_icnfp(10), s_cbmpr_rccnfp(10), s_cbmpr_conffg(10), &
         s_cbmpr_rocnfp(10), s_cbmpr_rmcnfp(10), s_cbmpr_ihtfp, s_cbmpr_rchtfp, s_cbmpr_htffg, &
         s_cbmpr_rohtfp, s_cbmpr_rmhtfp, s_cbmpr_isedfp(3), s_cbmpr_rcsdfp(3), s_cbmpr_sedffg(3), &
         s_cbmpr_rosdfp(3), s_cbmpr_rmsdfp(3), s_cbmpr_idqfp(3), s_cbmpr_rcdqfp(3), &
         s_cbmpr_isqfp(3, 3), s_cbmpr_rcsqfp(3, 3), s_cbmpr_gqffg(12), s_cbmpr_rodqfp(3), &
         s_cbmpr_rosqfp(3, 3), s_cbmpr_rmdqfp(3), s_cbmpr_rmsqfp(3, 3), s_cbmpr_ioxfp(2), &
         s_cbmpr_rcoxfp(2), s_cbmpr_oxffg(2), s_cbmpr_rooxfp(2), s_cbmpr_rmoxfp(2), &
         s_cbmpr_idnutx(4), s_cbmpr_rcdnux(4), s_cbmpr_isnutx(3, 2), s_cbmpr_rcsnux(3, 2), &
         s_cbmpr_nutffg(10), s_cbmpr_rodnux(4), s_cbmpr_rosnux(3, 2), s_cbmpr_rmdnux(4), &
         s_cbmpr_rmsnux(3, 2), s_cbmpr_iplkfp(5), s_cbmpr_rcpkfp(5), s_cbmpr_plkffg(5), &
         s_cbmpr_roplkx(5), s_cbmpr_rmplkx(5)
   INTEGER :: s_cbmpr_iphfp(2), s_cbmpr_rcphfp(2), s_cbmpr_phffg(2), s_cbmpr_rophfp(2), &
         s_cbmpr_rmphfp(2), s_cbmpr_iacidx(7), s_cbmpr_rcacix(7), s_cbmpr_aciffg(7), &
         s_cbmpr_roacix(7), s_cbmpr_rmacix(7)
   REAL :: s_cbmpr_delt, s_cbmpr_hyif(5), s_cbmpr_hyifc(mxcat, 5), s_cbmpr_volfrm(12), &
         s_cbmpr_volfrc, s_cbmpr_hyof(5), s_cbmpr_hyofc(mxcat, 5), s_cbmpr_hyrf(5), &
         s_cbmpr_hyrfc(mxcat, 5), s_cbmpr_cnif(10, 5), s_cbmpr_confrm(12, 10), &
         s_cbmpr_conid(5, 10), s_cbmpr_cqtyid(2, 10), s_cbmpr_confrc(10), s_cbmpr_cnof(10, 5), &
         s_cbmpr_cnrf(10, 5), s_cbmpr_htif(5), s_cbmpr_htfrm(12), s_cbmpr_htfrc, &
         s_cbmpr_htof(5), s_cbmpr_htrf(5), s_cbmpr_sdif(3, 5), s_cbmpr_sedfrm(12, 3), &
         s_cbmpr_sedfrc(3), s_cbmpr_sdof(3, 5), s_cbmpr_sdrf(3, 5), s_cbmpr_gqdif(3, 5), &
         s_cbmpr_gqsif(3, 3, 5), s_cbmpr_gqdfrm(12, 3), s_cbmpr_gqsfrm(12, 3, 3), &
         s_cbmpr_gqid(5, 3), s_cbmpr_gqtyid(2, 3), s_cbmpr_gqdfrc(3), s_cbmpr_gqsfrc(3, 3), &
         s_cbmpr_gqdof(3, 5), s_cbmpr_gqsof(3, 3, 5), s_cbmpr_gqdrf(3, 5), &
         s_cbmpr_gqsrf(3, 3, 5), s_cbmpr_oxif(2, 5), s_cbmpr_oxfrm(12, 2), s_cbmpr_oxfrc(2), &
         s_cbmpr_oxof(2, 5), s_cbmpr_oxrf(2, 5), s_cbmpr_dnuif(4, 5), s_cbmpr_snuif(3, 2, 5), &
         s_cbmpr_dnufrm(12, 4), s_cbmpr_snufrm(12, 3, 2), s_cbmpr_dnufrc(4), s_cbmpr_snufrc(3, 2), &
         s_cbmpr_dnuof(4, 5), s_cbmpr_snuof(3, 2, 5), s_cbmpr_dnurf(4, 5), s_cbmpr_snurf(3, 2, 5), &
         s_cbmpr_pkif(5, 5), s_cbmpr_plkfrm(12, 5), s_cbmpr_plkfrc(5), s_cbmpr_pkof(5, 5), &
         s_cbmpr_pkrf(5, 5), s_cbmpr_phif(2, 5), s_cbmpr_phfrm(12, 2), s_cbmpr_phfrc(2), &
         s_cbmpr_phof(2, 5), s_cbmpr_phrf(2, 5), s_cbmpr_acif(7, 5), s_cbmpr_acifrm(12, 7), &
         s_cbmpr_acifrc(7), s_cbmpr_acof(7, 5), s_cbmpr_acrf(7, 5)
   INTEGER :: s_cbmpr_dumbmp(14175)
   INTEGER :: s_cbmpr_asvec(1), s_cbmpr_unit(7), s_cbmpr_timfg(6), s_cbmpr_datim(5)
   REAL :: s_cbmpr_ivol, s_cbmpr_civol(mxcat), s_cbmpr_rovol, s_cbmpr_crovol(mxcat), &
         s_cbmpr_rmvol, s_cbmpr_crmvol(mxcat), s_cbmpr_icon(10), s_cbmpr_rocon(10), &
         s_cbmpr_rmcon(10), s_cbmpr_iheat, s_cbmpr_roheat, s_cbmpr_rmheat, s_cbmpr_ised(3), &
         s_cbmpr_rosed(3), s_cbmpr_rmsed(3), s_cbmpr_idqal(3), s_cbmpr_isqal(3, 3), &
         s_cbmpr_rodqal(3), s_cbmpr_rosqal(3, 3), s_cbmpr_rmdqal(3), s_cbmpr_rmsqal(3, 3), &
         s_cbmpr_iox(2), s_cbmpr_roox(2), s_cbmpr_rmox(2), s_cbmpr_idnut(4), &
         s_cbmpr_isnut(3, 2), s_cbmpr_rodnut(4), s_cbmpr_rosnut(3, 2), s_cbmpr_rmdnut(4), &
         s_cbmpr_rmsnut(3, 2), s_cbmpr_iplk(5), s_cbmpr_roplk(5), s_cbmpr_rmplk(5), &
         s_cbmpr_iph(2), s_cbmpr_roph(2), s_cbmpr_rmph(2), s_cbmpr_iacid(7), s_cbmpr_roacid(7), &
         s_cbmpr_rmacid(7)

   PUBLIC :: &
         s_cbmpr_bmpid, s_cbmpr_bmptyp, s_cbmpr_ncons, s_cbmpr_ngqual, s_cbmpr_ncats, s_cbmpr_nacid, s_cbmpr_pflag, &
         s_cbmpr_bflag, s_cbmpr_pivl, s_cbmpr_bivl, s_cbmpr_pyrend, s_cbmpr_byrend, s_cbmpr_bmppfg, s_cbmpr_bmpbfg, &
         s_cbmpr_messu, s_cbmpr_msgfl, s_cbmpr_bmpno, s_cbmpr_uunits, s_cbmpr_iunits, s_cbmpr_ounits, &
         s_cbmpr_punit, s_cbmpr_bunit, s_cbmpr_nday, s_cbmpr_ndays, s_cbmpr_hrfg, s_cbmpr_dayfg, s_cbmpr_stfg, &
         s_cbmpr_edayfg, s_cbmpr_emonfg, s_cbmpr_epyrfg, s_cbmpr_yr, s_cbmpr_mon, s_cbmpr_day, s_cbmpr_ivl, &
         s_cbmpr_ivl1, s_cbmpr_pivlno, s_cbmpr_nxtmon, s_cbmpr_spafp, s_cbmpr_spaknd, s_cbmpr_spivl, &
         s_cbmpr_spopno, s_cbmpr_spout, s_cbmpr_spnund, s_cbmpr_ivolfp, s_cbmpr_rcvolx, s_cbmpr_civlfp, &
         s_cbmpr_rccvfp, s_cbmpr_volffg, s_cbmpr_rovfp, s_cbmpr_crovfp, s_cbmpr_rmvfp, s_cbmpr_crmvfp, &
         s_cbmpr_icnfp, s_cbmpr_rccnfp, s_cbmpr_conffg, s_cbmpr_rocnfp, s_cbmpr_rmcnfp, s_cbmpr_ihtfp, &
         s_cbmpr_rchtfp, s_cbmpr_htffg, s_cbmpr_rohtfp, s_cbmpr_rmhtfp, s_cbmpr_isedfp, s_cbmpr_rcsdfp, &
         s_cbmpr_sedffg, s_cbmpr_rosdfp, s_cbmpr_rmsdfp, s_cbmpr_idqfp, s_cbmpr_rcdqfp, s_cbmpr_isqfp, &
         s_cbmpr_rcsqfp, s_cbmpr_gqffg, s_cbmpr_rodqfp, s_cbmpr_rosqfp, s_cbmpr_rmdqfp, s_cbmpr_rmsqfp, &
         s_cbmpr_ioxfp, s_cbmpr_rcoxfp, s_cbmpr_oxffg, s_cbmpr_rooxfp, s_cbmpr_rmoxfp, s_cbmpr_idnutx, &
         s_cbmpr_rcdnux, s_cbmpr_isnutx, s_cbmpr_rcsnux, s_cbmpr_nutffg, s_cbmpr_rodnux, s_cbmpr_rosnux, &
         s_cbmpr_rmdnux, s_cbmpr_rmsnux, s_cbmpr_iplkfp, s_cbmpr_rcpkfp, s_cbmpr_plkffg, s_cbmpr_roplkx, &
         s_cbmpr_rmplkx, s_cbmpr_iphfp, s_cbmpr_rcphfp, s_cbmpr_phffg, s_cbmpr_rophfp, s_cbmpr_rmphfp, &
         s_cbmpr_iacidx, s_cbmpr_rcacix, s_cbmpr_aciffg, s_cbmpr_roacix, s_cbmpr_rmacix, s_cbmpr_delt, &
         s_cbmpr_hyif, s_cbmpr_hyifc, s_cbmpr_volfrm, s_cbmpr_volfrc, s_cbmpr_hyof, s_cbmpr_hyofc, s_cbmpr_hyrf, &
         s_cbmpr_hyrfc, s_cbmpr_cnif, s_cbmpr_confrm, s_cbmpr_conid, s_cbmpr_cqtyid, s_cbmpr_confrc, s_cbmpr_cnof, &
         s_cbmpr_cnrf, s_cbmpr_htif, s_cbmpr_htfrm, s_cbmpr_htfrc, s_cbmpr_htof, s_cbmpr_htrf, s_cbmpr_sdif, &
         s_cbmpr_sedfrm, s_cbmpr_sedfrc, s_cbmpr_sdof, s_cbmpr_sdrf, s_cbmpr_gqdif, s_cbmpr_gqsif, s_cbmpr_gqdfrm, &
         s_cbmpr_gqsfrm, s_cbmpr_gqid, s_cbmpr_gqtyid, s_cbmpr_gqdfrc, s_cbmpr_gqsfrc, s_cbmpr_gqdof, &
         s_cbmpr_gqsof, s_cbmpr_gqdrf, s_cbmpr_gqsrf, s_cbmpr_oxif, s_cbmpr_oxfrm, s_cbmpr_oxfrc, s_cbmpr_oxof, &
         s_cbmpr_oxrf, s_cbmpr_dnuif, s_cbmpr_snuif, s_cbmpr_dnufrm, s_cbmpr_snufrm, s_cbmpr_dnufrc, &
         s_cbmpr_snufrc, s_cbmpr_dnuof, s_cbmpr_snuof, s_cbmpr_dnurf, s_cbmpr_snurf, s_cbmpr_pkif, s_cbmpr_plkfrm, &
         s_cbmpr_plkfrc, s_cbmpr_pkof, s_cbmpr_pkrf, s_cbmpr_phif, s_cbmpr_phfrm, s_cbmpr_phfrc, s_cbmpr_phof, &
         s_cbmpr_phrf, s_cbmpr_acif, s_cbmpr_acifrm, s_cbmpr_acifrc, s_cbmpr_acof, s_cbmpr_acrf, s_cbmpr_datim, &
         s_cbmpr_ivol, s_cbmpr_civol, s_cbmpr_rovol, s_cbmpr_crovol, s_cbmpr_rmvol, s_cbmpr_crmvol, s_cbmpr_icon, &
         s_cbmpr_rocon, s_cbmpr_rmcon, s_cbmpr_iheat, s_cbmpr_roheat, s_cbmpr_rmheat, s_cbmpr_ised, s_cbmpr_rosed, &
         s_cbmpr_rmsed, s_cbmpr_idqal, s_cbmpr_isqal, s_cbmpr_rodqal, s_cbmpr_rosqal, s_cbmpr_rmdqal, &
         s_cbmpr_rmsqal, s_cbmpr_iox, s_cbmpr_roox, s_cbmpr_rmox, s_cbmpr_idnut, s_cbmpr_isnut, s_cbmpr_rodnut, &
         s_cbmpr_rosnut, s_cbmpr_rmdnut, s_cbmpr_rmsnut, s_cbmpr_iplk, s_cbmpr_roplk, s_cbmpr_rmplk, s_cbmpr_iph, &
         s_cbmpr_roph, s_cbmpr_rmph, s_cbmpr_iacid, s_cbmpr_roacid, s_cbmpr_rmacid

   EQUIVALENCE &
         (s_cbmpr_bmpid, hspf_scratch_storage(1)), (s_cbmpr_bmptyp, hspf_scratch_storage(6)), &
         (s_cbmpr_ncons, hspf_scratch_storage(7)), (s_cbmpr_ngqual, hspf_scratch_storage(8)), &
         (s_cbmpr_ncats, hspf_scratch_storage(9)), (s_cbmpr_nacid, hspf_scratch_storage(10)), &
         (s_cbmpr_pflag, hspf_scratch_storage(11)), (s_cbmpr_bflag, hspf_scratch_storage(21)), &
         (s_cbmpr_pivl, hspf_scratch_storage(31)), (s_cbmpr_bivl, hspf_scratch_storage(32)), &
         (s_cbmpr_pyrend, hspf_scratch_storage(33)), (s_cbmpr_byrend, hspf_scratch_storage(34)), &
         (s_cbmpr_bmppfg, hspf_scratch_storage(35)), (s_cbmpr_bmpbfg, hspf_scratch_storage(36)), &
         (s_cbmpr_messu, hspf_scratch_storage(37)), (s_cbmpr_msgfl, hspf_scratch_storage(38)), &
         (s_cbmpr_bmpno, hspf_scratch_storage(39)), (s_cbmpr_duma, hspf_scratch_storage(40)), &
         (s_cbmpr_uunits, hspf_scratch_storage(42)), (s_cbmpr_iunits, hspf_scratch_storage(43)), &
         (s_cbmpr_ounits, hspf_scratch_storage(44)), (s_cbmpr_punit, hspf_scratch_storage(45)), &
         (s_cbmpr_bunit, hspf_scratch_storage(47)), (s_cbmpr_nday, hspf_scratch_storage(49)), &
         (s_cbmpr_delt, hspf_scratch_storage(61)), (s_cbmpr_ndays, hspf_scratch_storage(62)), &
         (s_cbmpr_hrfg, hspf_scratch_storage(63)), (s_cbmpr_dayfg, hspf_scratch_storage(64)), &
         (s_cbmpr_stfg, hspf_scratch_storage(65)), (s_cbmpr_edayfg, hspf_scratch_storage(66)), &
         (s_cbmpr_emonfg, hspf_scratch_storage(67)), (s_cbmpr_epyrfg, hspf_scratch_storage(68)), &
         (s_cbmpr_ebyrfg, hspf_scratch_storage(69)), (s_cbmpr_yr, hspf_scratch_storage(70)), &
         (s_cbmpr_mon, hspf_scratch_storage(71)), (s_cbmpr_day, hspf_scratch_storage(72)), &
         (s_cbmpr_hr, hspf_scratch_storage(73)), (s_cbmpr_min, hspf_scratch_storage(74)), &
         (s_cbmpr_ivl, hspf_scratch_storage(75)), (s_cbmpr_ivl1, hspf_scratch_storage(76)), &
         (s_cbmpr_pivlno, hspf_scratch_storage(77)), (s_cbmpr_bivlno, hspf_scratch_storage(78)), &
         (s_cbmpr_nxtmon, hspf_scratch_storage(79)), (s_cbmpr_spafp, hspf_scratch_storage(80)), &
         (s_cbmpr_spaknd, hspf_scratch_storage(81)), (s_cbmpr_spivl, hspf_scratch_storage(82)), &
         (s_cbmpr_spopno, hspf_scratch_storage(83)), (s_cbmpr_spout, hspf_scratch_storage(84)), &
         (s_cbmpr_spnund, hspf_scratch_storage(85)), (s_cbmpr_hyif, hspf_scratch_storage(86)), &
         (s_cbmpr_ivolfp, hspf_scratch_storage(91)), (s_cbmpr_rcvolx, hspf_scratch_storage(92)), &
         (s_cbmpr_hyifc, hspf_scratch_storage(93)), (s_cbmpr_civlfp, hspf_scratch_storage(593)), &
         (s_cbmpr_rccvfp, hspf_scratch_storage(693)), (s_cbmpr_volffg, hspf_scratch_storage(793)), &
         (s_cbmpr_volfrm, hspf_scratch_storage(794)), (s_cbmpr_volfrc, hspf_scratch_storage(806)), &
         (s_cbmpr_hyof, hspf_scratch_storage(807)), (s_cbmpr_rovfp, hspf_scratch_storage(812)), &
         (s_cbmpr_hyofc, hspf_scratch_storage(813)), (s_cbmpr_crovfp, hspf_scratch_storage(1313)), &
         (s_cbmpr_hyrf, hspf_scratch_storage(1413)), (s_cbmpr_rmvfp, hspf_scratch_storage(1418)), &
         (s_cbmpr_hyrfc, hspf_scratch_storage(1419)), (s_cbmpr_crmvfp, hspf_scratch_storage(1919)), &
         (s_cbmpr_cnif, hspf_scratch_storage(2019)), (s_cbmpr_icnfp, hspf_scratch_storage(2069)), &
         (s_cbmpr_rccnfp, hspf_scratch_storage(2079)), (s_cbmpr_conffg, hspf_scratch_storage(2089))&
         , &
         (s_cbmpr_confrm, hspf_scratch_storage(2099)), (s_cbmpr_conid, hspf_scratch_storage(2219)), &
         (s_cbmpr_cqtyid, hspf_scratch_storage(2269)), (s_cbmpr_confrc, hspf_scratch_storage(2289))&
         , &
         (s_cbmpr_cnof, hspf_scratch_storage(2299)), (s_cbmpr_rocnfp, hspf_scratch_storage(2349)), &
         (s_cbmpr_cnrf, hspf_scratch_storage(2359)), (s_cbmpr_rmcnfp, hspf_scratch_storage(2409)), &
         (s_cbmpr_htif, hspf_scratch_storage(2419)), (s_cbmpr_ihtfp, hspf_scratch_storage(2424)), &
         (s_cbmpr_rchtfp, hspf_scratch_storage(2425)), (s_cbmpr_htffg, hspf_scratch_storage(2426)), &
         (s_cbmpr_htfrm, hspf_scratch_storage(2427)), (s_cbmpr_htfrc, hspf_scratch_storage(2439)), &
         (s_cbmpr_htof, hspf_scratch_storage(2440)), (s_cbmpr_rohtfp, hspf_scratch_storage(2445)), &
         (s_cbmpr_htrf, hspf_scratch_storage(2446)), (s_cbmpr_rmhtfp, hspf_scratch_storage(2451)), &
         (s_cbmpr_sdif, hspf_scratch_storage(2452)), (s_cbmpr_isedfp, hspf_scratch_storage(2467)), &
         (s_cbmpr_rcsdfp, hspf_scratch_storage(2470)), (s_cbmpr_sedffg, hspf_scratch_storage(2473))&
         , &
         (s_cbmpr_sedfrm, hspf_scratch_storage(2476)), (s_cbmpr_sedfrc, hspf_scratch_storage(2512))&
         , &
         (s_cbmpr_sdof, hspf_scratch_storage(2515)), (s_cbmpr_rosdfp, hspf_scratch_storage(2530)), &
         (s_cbmpr_sdrf, hspf_scratch_storage(2533)), (s_cbmpr_rmsdfp, hspf_scratch_storage(2548)), &
         (s_cbmpr_gqdif, hspf_scratch_storage(2551)), (s_cbmpr_idqfp, hspf_scratch_storage(2566)), &
         (s_cbmpr_rcdqfp, hspf_scratch_storage(2569)), (s_cbmpr_gqsif, hspf_scratch_storage(2572)), &
         (s_cbmpr_isqfp, hspf_scratch_storage(2617)), (s_cbmpr_rcsqfp, hspf_scratch_storage(2626)), &
         (s_cbmpr_gqffg, hspf_scratch_storage(2635)), (s_cbmpr_gqdfrm, hspf_scratch_storage(2647)), &
         (s_cbmpr_gqsfrm, hspf_scratch_storage(2683)), (s_cbmpr_gqid, hspf_scratch_storage(2791)), &
         (s_cbmpr_gqtyid, hspf_scratch_storage(2806)), (s_cbmpr_gqdfrc, hspf_scratch_storage(2812))&
         , &
         (s_cbmpr_gqsfrc, hspf_scratch_storage(2815)), (s_cbmpr_gqdof, hspf_scratch_storage(2824)), &
         (s_cbmpr_rodqfp, hspf_scratch_storage(2839)), (s_cbmpr_gqsof, hspf_scratch_storage(2842)), &
         (s_cbmpr_rosqfp, hspf_scratch_storage(2887)), (s_cbmpr_gqdrf, hspf_scratch_storage(2896)), &
         (s_cbmpr_rmdqfp, hspf_scratch_storage(2911)), (s_cbmpr_gqsrf, hspf_scratch_storage(2914)), &
         (s_cbmpr_rmsqfp, hspf_scratch_storage(2959)), (s_cbmpr_oxif, hspf_scratch_storage(2968)), &
         (s_cbmpr_ioxfp, hspf_scratch_storage(2978)), (s_cbmpr_rcoxfp, hspf_scratch_storage(2980)), &
         (s_cbmpr_oxffg, hspf_scratch_storage(2982)), (s_cbmpr_oxfrm, hspf_scratch_storage(2984)), &
         (s_cbmpr_oxfrc, hspf_scratch_storage(3008)), (s_cbmpr_oxof, hspf_scratch_storage(3010)), &
         (s_cbmpr_rooxfp, hspf_scratch_storage(3020)), (s_cbmpr_oxrf, hspf_scratch_storage(3022)), &
         (s_cbmpr_rmoxfp, hspf_scratch_storage(3032)), (s_cbmpr_dnuif, hspf_scratch_storage(3034)), &
         (s_cbmpr_idnutx, hspf_scratch_storage(3054)), (s_cbmpr_rcdnux, hspf_scratch_storage(3058))&
         , &
         (s_cbmpr_snuif, hspf_scratch_storage(3062)), (s_cbmpr_isnutx, hspf_scratch_storage(3092)), &
         (s_cbmpr_rcsnux, hspf_scratch_storage(3098)), (s_cbmpr_nutffg, hspf_scratch_storage(3104))&
         , &
         (s_cbmpr_dnufrm, hspf_scratch_storage(3114)), (s_cbmpr_snufrm, hspf_scratch_storage(3162))&
         , &
         (s_cbmpr_dnufrc, hspf_scratch_storage(3234)), (s_cbmpr_snufrc, hspf_scratch_storage(3238))&
         , &
         (s_cbmpr_dnuof, hspf_scratch_storage(3244)), (s_cbmpr_rodnux, hspf_scratch_storage(3264)), &
         (s_cbmpr_snuof, hspf_scratch_storage(3268)), (s_cbmpr_rosnux, hspf_scratch_storage(3298)), &
         (s_cbmpr_dnurf, hspf_scratch_storage(3304)), (s_cbmpr_rmdnux, hspf_scratch_storage(3324)), &
         (s_cbmpr_snurf, hspf_scratch_storage(3328)), (s_cbmpr_rmsnux, hspf_scratch_storage(3358)), &
         (s_cbmpr_pkif, hspf_scratch_storage(3364)), (s_cbmpr_iplkfp, hspf_scratch_storage(3389)), &
         (s_cbmpr_rcpkfp, hspf_scratch_storage(3394)), (s_cbmpr_plkffg, hspf_scratch_storage(3399))&
         , &
         (s_cbmpr_plkfrm, hspf_scratch_storage(3404)), (s_cbmpr_plkfrc, hspf_scratch_storage(3464))&
         , &
         (s_cbmpr_pkof, hspf_scratch_storage(3469)), (s_cbmpr_roplkx, hspf_scratch_storage(3494)), &
         (s_cbmpr_pkrf, hspf_scratch_storage(3499)), (s_cbmpr_rmplkx, hspf_scratch_storage(3524)), &
         (s_cbmpr_phif, hspf_scratch_storage(3529)), (s_cbmpr_iphfp, hspf_scratch_storage(3539)), &
         (s_cbmpr_rcphfp, hspf_scratch_storage(3541)), (s_cbmpr_phffg, hspf_scratch_storage(3543)), &
         (s_cbmpr_phfrm, hspf_scratch_storage(3545)), (s_cbmpr_phfrc, hspf_scratch_storage(3569)), &
         (s_cbmpr_phof, hspf_scratch_storage(3571)), (s_cbmpr_rophfp, hspf_scratch_storage(3581)), &
         (s_cbmpr_phrf, hspf_scratch_storage(3583)), (s_cbmpr_rmphfp, hspf_scratch_storage(3593)), &
         (s_cbmpr_acif, hspf_scratch_storage(3595)), (s_cbmpr_iacidx, hspf_scratch_storage(3630)), &
         (s_cbmpr_rcacix, hspf_scratch_storage(3637)), (s_cbmpr_aciffg, hspf_scratch_storage(3644))&
         , &
         (s_cbmpr_acifrm, hspf_scratch_storage(3651)), (s_cbmpr_acifrc, hspf_scratch_storage(3735))&
         , &
         (s_cbmpr_acof, hspf_scratch_storage(3742)), (s_cbmpr_roacix, hspf_scratch_storage(3777)), &
         (s_cbmpr_acrf, hspf_scratch_storage(3784)), (s_cbmpr_rmacix, hspf_scratch_storage(3819)), &
         (s_cbmpr_dumbmp, hspf_scratch_storage(3826))
   EQUIVALENCE(s_cbmpr_asvec, s_cbmpr_bmpid(1)), (s_cbmpr_unit, s_cbmpr_uunits), (s_cbmpr_timfg, &
         s_cbmpr_hrfg), (s_cbmpr_datim, s_cbmpr_yr), (s_cbmpr_ivol, s_cbmpr_hyif(1)), (&
         s_cbmpr_civol, &
         s_cbmpr_hyifc(1, 1)), (s_cbmpr_rovol, s_cbmpr_hyof(1)), (s_cbmpr_crovol, &
         s_cbmpr_hyofc(1, 1)), (s_cbmpr_rmvol, s_cbmpr_hyrf(1)), (s_cbmpr_crmvol, s_cbmpr_hyrfc(1, &
         1)), (s_cbmpr_icon, s_cbmpr_cnif(1, 1)), (s_cbmpr_rocon, s_cbmpr_cnof(1, 1)), (&
         s_cbmpr_rmcon, &
         s_cbmpr_cnrf(1, 1)), (s_cbmpr_iheat, s_cbmpr_htif(1)), (s_cbmpr_roheat, &
         s_cbmpr_htof(1)), (s_cbmpr_rmheat, s_cbmpr_htrf(1)), (s_cbmpr_ised, s_cbmpr_sdif(1, 1)), (&
         s_cbmpr_rosed, s_cbmpr_sdof(1, 1)), (s_cbmpr_rmsed, s_cbmpr_sdrf(1, 1)), (s_cbmpr_idqal, &
         s_cbmpr_gqdif(1, 1)), (s_cbmpr_isqal, s_cbmpr_gqsif(1, 1, 1)), (s_cbmpr_rodqal, &
         s_cbmpr_gqdof(1, 1))
   EQUIVALENCE(s_cbmpr_rosqal, s_cbmpr_gqsof(1, 1, 1)), (s_cbmpr_rmdqal, s_cbmpr_gqdrf(1, 1)), (&
         s_cbmpr_rmsqal, s_cbmpr_gqsrf(1, 1, 1)), (s_cbmpr_iox, s_cbmpr_oxif(1, 1)), (s_cbmpr_roox, &
         s_cbmpr_oxof(1, 1)), (s_cbmpr_rmox, s_cbmpr_oxrf(1, 1)), (s_cbmpr_idnut, s_cbmpr_dnuif(1, &
         1)), (s_cbmpr_isnut, s_cbmpr_snuif(1, 1, 1)), (s_cbmpr_rodnut, s_cbmpr_dnuof(1, 1)), (&
         s_cbmpr_rosnut&
         , s_cbmpr_snuof(1, 1, 1)), (s_cbmpr_rmdnut, s_cbmpr_dnurf(1, 1)), (s_cbmpr_rmsnut, &
         s_cbmpr_snurf(1, &
         1, 1)), (s_cbmpr_iplk, s_cbmpr_pkif(1, 1)), (s_cbmpr_roplk, s_cbmpr_pkof(1, 1)), (&
         s_cbmpr_rmplk, &
         s_cbmpr_pkrf(1, 1)), (s_cbmpr_iph, &
         s_cbmpr_phif(1, 1)), (s_cbmpr_roph, s_cbmpr_phof(1, 1)), (s_cbmpr_rmph, s_cbmpr_phrf(1, 1)&
         ), (&
         s_cbmpr_iacid, s_cbmpr_acif(1, 1)), (s_cbmpr_roacid, s_cbmpr_acof(1, 1))
   EQUIVALENCE(s_cbmpr_rmacid, s_cbmpr_acrf(1, 1))
