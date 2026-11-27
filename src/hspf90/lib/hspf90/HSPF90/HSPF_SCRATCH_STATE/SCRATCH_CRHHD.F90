MODULE hspf_scratch_crhhd
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhhd_acidfg, adfg => s_crhhd_adfg, akappa => s_crhhd_akappa, asvec => s_crhhd_asvec, &
         & aux1fg => s_crhhd_aux1fg, aux2fg => s_crhhd_aux2fg, aux3fg => s_crhhd_aux3fg, avdep => &
         s_crhhd_avdep, &
         & avdfp => s_crhhd_avdfp, avsect => s_crhhd_avsect, avsfp => s_crhhd_avsfp, avvel => s_crhhd_avvel, &
         & avvfp => s_crhhd_avvfp, bflag => s_crhhd_bflag, bivl => s_crhhd_bivl, bivlno => s_crhhd_bivlno, &
         & bunit => s_crhhd_bunit, byrend => s_crhhd_byrend, categ => s_crhhd_categ, cdfvfp => &
         s_crhhd_cdfvfp, &
         & cdfvol => s_crhhd_cdfvol, cevap => s_crhhd_cevap, cevapc => s_crhhd_cevapc, cevapf => &
         s_crhhd_cevapf, &
         & cevapp => s_crhhd_cevapp, cfvol => s_crhhd_cfvol, cfvolc => s_crhhd_cfvolc, cfvolf => &
         s_crhhd_cfvolf, &
         & cfvolp => s_crhhd_cfvolp, cgeom1 => s_crhhd_cgeom1, cgeom2 => s_crhhd_cgeom2, cgeom3 => &
         s_crhhd_cgeom3, &
         & cgeom4 => s_crhhd_cgeom4, civlfp => s_crhhd_civlfp, civol => s_crhhd_civol, clenth => &
         s_crhhd_clenth, &
         & cmann => s_crhhd_cmann, cnode1 => s_crhhd_cnode1, cnode2 => s_crhhd_cnode2, co => s_crhhd_co, &
         & codgtx => s_crhhd_codgtx, coff1 => s_crhhd_coff1, coff2 => s_crhhd_coff2, cofp => s_crhhd_cofp, &
         & cogtc => s_crhhd_cogtc, cogte => s_crhhd_cogte, cogtp => s_crhhd_cogtp, coks => s_crhhd_coks, &
         & colifp => s_crhhd_colifp, colind => s_crhhd_colind, consfg => s_crhhd_consfg, convf => &
         s_crhhd_convf, &
         & convfm => s_crhhd_convfm, corel => s_crhhd_corel, cotdgt => s_crhhd_cotdgt, covfp => &
         s_crhhd_covfp, &
         & covol => s_crhhd_covol, cprec => s_crhhd_cprec, cprecc => s_crhhd_cprecc, cprecf => &
         s_crhhd_cprecf, &
         & cq0 => s_crhhd_cq0, cqic => s_crhhd_cqic, cro => s_crhhd_cro, crofp => s_crhhd_crofp, &
         & crovfp => s_crhhd_crovfp, crovol => s_crhhd_crovol, cshape => s_crhhd_cshape, cvol => &
         s_crhhd_cvol, &
         & cvolfp => s_crhhd_cvolfp, datim => s_crhhd_datim, day => s_crhhd_day, dayfg => s_crhhd_dayfg, &
         & db50 => s_crhhd_db50, delt => s_crhhd_delt, delt60 => s_crhhd_delt60, delth => s_crhhd_delth, &
         & delts => s_crhhd_delts, dep => s_crhhd_dep, depfp => s_crhhd_depfp, dts => s_crhhd_dts, &
         & dumdwo => s_crhhd_dumdwo, dumdwq => s_crhhd_dumdwq, dumdww => s_crhhd_dumdww, dumgen => &
         s_crhhd_dumgen, &
         & dumirr => s_crhhd_dumirr, dumrch => s_crhhd_dumrch, dumy => s_crhhd_dumy, dumz => s_crhhd_dumz, &
         & dwdeca => s_crhhd_dwdeca, dwhead => s_crhhd_dwhead, dwunit => s_crhhd_dwunit, dwwqfg => &
         s_crhhd_dwwqfg, &
         & dwwqnm => s_crhhd_dwwqnm, dwwqun => s_crhhd_dwwqun, ebyrfg => s_crhhd_ebyrfg, edayfg => &
         s_crhhd_edayfg, &
         & emonfg => s_crhhd_emonfg, epyrfg => s_crhhd_epyrfg, facta1 => s_crhhd_facta1, funct => &
         s_crhhd_funct, &
         & gam => s_crhhd_gam, gqfg => s_crhhd_gqfg, grav => s_crhhd_grav, hr => s_crhhd_hr, &
         & hrad => s_crhhd_hrad, hradfp => s_crhhd_hradfp, hrfg => s_crhhd_hrfg, htfg => s_crhhd_htfg, &
         & hycf1 => s_crhhd_hycf1, hycf1c => s_crhhd_hycf1c, hycf1x => s_crhhd_hycf1x, hycf2 => &
         s_crhhd_hycf2, &
         & hycf2c => s_crhhd_hycf2c, hydrfg => s_crhhd_hydrfg, hyecnt => s_crhhd_hyecnt, hyif => &
         s_crhhd_hyif, &
         & hyifc => s_crhhd_hyifc, hyircf => s_crhhd_hyircf, hypm1 => s_crhhd_hypm1, hyst => s_crhhd_hyst, &
         & hystx => s_crhhd_hystx, hywcnt => s_crhhd_hywcnt, idwfp => s_crhhd_idwfp, idwqfp => &
         s_crhhd_idwqfp, &
         & idwwq => s_crhhd_idwwq, irexit => s_crhhd_irexit, irminv => s_crhhd_irminv, iunits => &
         s_crhhd_iunits, &
         & ivl => s_crhhd_ivl, ivl1 => s_crhhd_ivl1, ivol => s_crhhd_ivol, ivoldw => s_crhhd_ivoldw, &
         & ivolfp => s_crhhd_ivolfp, ks => s_crhhd_ks, len => s_crhhd_len, lkfg => s_crhhd_lkfg, &
         & messu => s_crhhd_messu, min => s_crhhd_min, mon => s_crhhd_mon, msgfl => s_crhhd_msgfl, &
         & ncats => s_crhhd_ncats, ncogt => s_crhhd_ncogt, ncols => s_crhhd_ncols, ncond => s_crhhd_ncond, &
         & nday => s_crhhd_nday, ndays => s_crhhd_ndays, ndinit => s_crhhd_ndinit, ndmax => s_crhhd_ndmax, &
         & ndsurc => s_crhhd_ndsurc, ndwqin => s_crhhd_ndwqin, nelev => s_crhhd_nelev, nexits => &
         s_crhhd_nexits, &
         & nlocin => s_crhhd_nlocin, nnode => s_crhhd_nnode, nodex => s_crhhd_nodex, nodfv => s_crhhd_nodfv, &
         & nodgt => s_crhhd_nodgt, norif => s_crhhd_norif, nponda => s_crhhd_nponda, nqin => s_crhhd_nqin, &
         & nrows => s_crhhd_nrows, nutfg => s_crhhd_nutfg, nweir => s_crhhd_nweir, nxtmon => s_crhhd_nxtmon, &
         & o => s_crhhd_o, ocd => s_crhhd_ocd, odfvfg => s_crhhd_odfvfg, odgtfg => s_crhhd_odgtfg, &
         & odgtfp => s_crhhd_odgtfp, oflap => s_crhhd_oflap, oflo => s_crhhd_oflo, ofp => s_crhhd_ofp, &
         & ogeom1 => s_crhhd_ogeom1, ogeom2 => s_crhhd_ogeom2, ogeom3 => s_crhhd_ogeom3, ogeom4 => &
         s_crhhd_ogeom4, &
         & onode1 => s_crhhd_onode1, onode2 => s_crhhd_onode2, ooff => s_crhhd_ooff, orat => s_crhhd_orat, &
         & os => s_crhhd_os, oshape => s_crhhd_oshape, otype => s_crhhd_otype, ounits => s_crhhd_ounits, &
         & outdgt => s_crhhd_outdgt, ovfp => s_crhhd_ovfp, ovol => s_crhhd_ovol, oxfg => s_crhhd_oxfg, &
         & pevfp => s_crhhd_pevfp, pflag => s_crhhd_pflag, phfg => s_crhhd_phfg, pivl => s_crhhd_pivl, &
         & pivlno => s_crhhd_pivlno, plkfg => s_crhhd_plkfg, potev => s_crhhd_potev, prec => s_crhhd_prec, &
         & precfp => s_crhhd_precfp, previ2 => s_crhhd_previ2, previn => s_crhhd_previn, prevol => &
         s_crhhd_prevol, &
         & prevw2 => s_crhhd_prevw2, prevwq => s_crhhd_prevwq, prsfp => s_crhhd_prsfp, prsupy => &
         s_crhhd_prsupy, &
         & punit => s_crhhd_punit, pyrend => s_crhhd_pyrend, rccvfp => s_crhhd_rccvfp, rchbfg => &
         s_crhhd_rchbfg, &
         & rchid => s_crhhd_rchid, rchno => s_crhhd_rchno, rchpfg => s_crhhd_rchpfg, rchtab => &
         s_crhhd_rchtab, &
         & rcvfp => s_crhhd_rcvfp, rirdem => s_crhhd_rirdem, rirdmx => s_crhhd_rirdmx, rirsht => &
         s_crhhd_rirsht, &
         & rirshx => s_crhhd_rirshx, rirwdl => s_crhhd_rirwdl, ro => s_crhhd_ro, rodwwq => s_crhhd_rodwwq, &
         & roflo => s_crhhd_roflo, rofp => s_crhhd_rofp, ros => s_crhhd_ros, rovfp => s_crhhd_rovfp, &
         & rovol => s_crhhd_rovol, rowpt => s_crhhd_rowpt, rowqfp => s_crhhd_rowqfp, safp => s_crhhd_safp, &
         & sarea => s_crhhd_sarea, sedfg => s_crhhd_sedfg, slope => s_crhhd_slope, spafp => s_crhhd_spafp, &
         & spaknd => s_crhhd_spaknd, spivl => s_crhhd_spivl, spnund => s_crhhd_spnund, spopno => &
         s_crhhd_spopno, &
         & spout => s_crhhd_spout, stage => s_crhhd_stage, stagfp => s_crhhd_stagfp, stcor => s_crhhd_stcor, &
         & stfg => s_crhhd_stfg, tau => s_crhhd_tau, taufp => s_crhhd_taufp, timfg => s_crhhd_timfg, &
         & twid => s_crhhd_twid, twidfp => s_crhhd_twidfp, unit => s_crhhd_unit, ustar => s_crhhd_ustar, &
         & ustfp => s_crhhd_ustfp, uunits => s_crhhd_uunits, vconfg => s_crhhd_vconfg, vevfp => &
         s_crhhd_vevfp, &
         & vol => s_crhhd_vol, volev => s_crhhd_volev, volfp => s_crhhd_volfp, vols => s_crhhd_vols, &
         & volume => s_crhhd_volume, vzerpt => s_crhhd_vzerpt, wcd => s_crhhd_wcd, wcd2 => s_crhhd_wcd2, &
         & wec => s_crhhd_wec, wflap => s_crhhd_wflap, wgeom1 => s_crhhd_wgeom1, wgeom2 => s_crhhd_wgeom2, &
         & wgeom3 => s_crhhd_wgeom3, wgeom4 => s_crhhd_wgeom4, wnode1 => s_crhhd_wnode1, wnode2 => &
         s_crhhd_wnode2, &
         & woff => s_crhhd_woff, wshape => s_crhhd_wshape, wtype => s_crhhd_wtype, yr => s_crhhd_yr, &
         & maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, akappa, asvec, aux1fg, aux2fg, aux3fg, avdep, &
         & avdfp, avsect, avsfp, avvel, avvfp, bflag, bivl, bivlno, &
         & bunit, byrend, categ, cdfvfp, cdfvol, cevap, cevapc, cevapf, &
         & cevapp, cfvol, cfvolc, cfvolf, cfvolp, cgeom1, cgeom2, cgeom3, &
         & cgeom4, civlfp, civol, clenth, cmann, cnode1, cnode2, co, &
         & codgtx, coff1, coff2, cofp, cogtc, cogte, cogtp, coks, &
         & colifp, colind, consfg, convf, convfm, corel, cotdgt, covfp, &
         & covol, cprec, cprecc, cprecf, cq0, cqic, cro, crofp, &
         & crovfp, crovol, cshape, cvol, cvolfp, datim, day, dayfg, &
         & db50, delt, delt60, delth, delts, dep, depfp, dts, &
         & dumdwo, dumdwq, dumdww, dumgen, dumirr, dumrch, dumy, dumz, &
         & dwdeca, dwhead, dwunit, dwwqfg, dwwqnm, dwwqun, ebyrfg, edayfg, &
         & emonfg, epyrfg, facta1, funct, gam, gqfg, grav, hr, &
         & hrad, hradfp, hrfg, htfg, hycf1, hycf1c, hycf1x, hycf2, &
         & hycf2c, hydrfg, hyecnt, hyif, hyifc, hyircf, hypm1, hyst, &
         & hystx, hywcnt, idwfp, idwqfp, idwwq, irexit, irminv, iunits, &
         & ivl, ivl1, ivol, ivoldw, ivolfp, ks, len, lkfg, &
         & messu, min, mon, msgfl, ncats, ncogt, ncols, ncond, &
         & nday, ndays, ndinit, ndmax, ndsurc, ndwqin, nelev, nexits, &
         & nlocin, nnode, nodex, nodfv, nodgt, norif, nponda, nqin, &
         & nrows, nutfg, nweir, nxtmon, o, ocd, odfvfg, odgtfg, &
         & odgtfp, oflap, oflo, ofp, ogeom1, ogeom2, ogeom3, ogeom4, &
         & onode1, onode2, ooff, orat, os, oshape, otype, ounits, &
         & outdgt, ovfp, ovol, oxfg, pevfp, pflag, phfg, pivl, &
         & pivlno, plkfg, potev, prec, precfp, previ2, previn, prevol, &
         & prevw2, prevwq, prsfp, prsupy, punit, pyrend, rccvfp, rchbfg, &
         & rchid, rchno, rchpfg, rchtab, rcvfp, rirdem, rirdmx, rirsht, &
         & rirshx, rirwdl, ro, rodwwq, roflo, rofp, ros, rovfp, &
         & rovol, rowpt, rowqfp, safp, sarea, sedfg, slope, spafp, &
         & spaknd, spivl, spnund, spopno, spout, stage, stagfp, stcor, &
         & stfg, tau, taufp, timfg, twid, twidfp, unit, ustar, &
         & ustfp, uunits, vconfg, vevfp, vol, volev, volfp, vols, &
         & volume, vzerpt, wcd, wcd2, wec, wflap, wgeom1, wgeom2, &
         & wgeom3, wgeom4, wnode1, wnode2, woff, wshape, wtype, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhhd
