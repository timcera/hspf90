   ! CRHSH.INC
   INTEGER :: s_crhsh_mxsp, s_crhsh_mxpl
   PARAMETER(s_crhsh_mxsp=250)
   PARAMETER(s_crhsh_mxpl=10)
   INTEGER :: s_crhsh_hydrfg, s_crhsh_adfg, s_crhsh_consfg, s_crhsh_htfg, s_crhsh_sedfg, &
         s_crhsh_gqfg, s_crhsh_oxfg, s_crhsh_nutfg, s_crhsh_plkfg, s_crhsh_phfg, s_crhsh_acidfg, &
         s_crhsh_dumz(2), s_crhsh_pflag(11), s_crhsh_bflag(11), s_crhsh_dumy(1), s_crhsh_pivl, &
         s_crhsh_bivl, s_crhsh_pyrend, s_crhsh_byrend, s_crhsh_rchpfg, s_crhsh_rchbfg, &
         s_crhsh_uunits, s_crhsh_iunits, s_crhsh_ounits, s_crhsh_punit(2), s_crhsh_bunit(2), &
         s_crhsh_messu, s_crhsh_msgfl, s_crhsh_rchno, s_crhsh_rchid(5), s_crhsh_nday(12), &
         s_crhsh_ndays, s_crhsh_lkfg, s_crhsh_nexits, s_crhsh_hrfg, s_crhsh_dayfg, s_crhsh_stfg, &
         s_crhsh_edayfg, s_crhsh_emonfg, s_crhsh_epyrfg, s_crhsh_ebyrfg, s_crhsh_yr, s_crhsh_mon, &
         s_crhsh_day, s_crhsh_hr, s_crhsh_min, s_crhsh_ivl, s_crhsh_ivl1, s_crhsh_pivlno, &
         s_crhsh_bivlno, s_crhsh_nxtmon, s_crhsh_spafp, s_crhsh_spaknd, s_crhsh_spivl, &
         s_crhsh_spopno, s_crhsh_spout, s_crhsh_spnund, s_crhsh_dumgen(13), s_crhsh_topfl, &
         s_crhsh_vegfl, s_crhsh_nssp, s_crhsh_tsa(s_crhsh_mxsp, 12), s_crhsh_disl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_disr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_widl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_widr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_habsl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_habsr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_hdeml(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_hdemr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_nvpl(s_crhsh_mxsp), &
         s_crhsh_nvpr(s_crhsh_mxsp), s_crhsh_jday
   REAL :: s_crhsh_delt, s_crhsh_delt60, s_crhsh_delts, s_crhsh_twid, s_crhsh_solrad, &
         s_crhsh_dsolar, s_crhsh_shdfac, s_crhsh_latdeg, s_crhsh_londeg, s_crhsh_lonstd, &
         s_crhsh_denl(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_denr(s_crhsh_mxsp, s_crhsh_mxpl), &
         s_crhsh_latrad, s_crhsh_so(s_crhsh_mxsp), s_crhsh_tsal(s_crhsh_mxsp), s_crhsh_tsar(&
         s_crhsh_mxsp), &
         s_crhsh_skop(s_crhsh_mxsp), s_crhsh_vsal(s_crhsh_mxsp), s_crhsh_vsar(s_crhsh_mxsp), &
         s_crhsh_dlt1, &
         s_crhsh_dec, s_crhsh_hfdlt, s_crhsh_df
   INTEGER :: s_crhsh_dum1(4482), s_crhsh_dum2(9909), s_crhsh_dum3(4), s_crhsh_dum4(277), &
         s_crhsh_dum5(7806), s_crhsh_dumrch(1395)
   INTEGER :: s_crhsh_asvec(11), s_crhsh_unit(7), s_crhsh_timfg(6), s_crhsh_datim(5)

   PUBLIC :: &
         s_crhsh_mxsp, s_crhsh_mxpl, s_crhsh_uunits, s_crhsh_messu, s_crhsh_msgfl, s_crhsh_rchno, s_crhsh_dayfg, &
         s_crhsh_mon, s_crhsh_day, s_crhsh_hr, s_crhsh_topfl, s_crhsh_vegfl, s_crhsh_nssp, s_crhsh_tsa, &
         s_crhsh_disl, s_crhsh_disr, s_crhsh_widl, s_crhsh_widr, s_crhsh_habsl, s_crhsh_habsr, s_crhsh_hdeml, &
         s_crhsh_hdemr, s_crhsh_nvpl, s_crhsh_nvpr, s_crhsh_jday, s_crhsh_twid, s_crhsh_solrad, s_crhsh_dsolar, &
         s_crhsh_shdfac, s_crhsh_latdeg, s_crhsh_londeg, s_crhsh_lonstd, s_crhsh_denl, s_crhsh_denr, &
         s_crhsh_latrad, s_crhsh_so, s_crhsh_tsal, s_crhsh_tsar, s_crhsh_skop, s_crhsh_vsal, s_crhsh_vsar, &
         s_crhsh_dlt1, s_crhsh_dec, s_crhsh_hfdlt, s_crhsh_df

   EQUIVALENCE &
         (s_crhsh_hydrfg, hspf_scratch_storage(1)), (s_crhsh_adfg, hspf_scratch_storage(2)), &
         (s_crhsh_consfg, hspf_scratch_storage(3)), (s_crhsh_htfg, hspf_scratch_storage(4)), &
         (s_crhsh_sedfg, hspf_scratch_storage(5)), (s_crhsh_gqfg, hspf_scratch_storage(6)), &
         (s_crhsh_oxfg, hspf_scratch_storage(7)), (s_crhsh_nutfg, hspf_scratch_storage(8)), &
         (s_crhsh_plkfg, hspf_scratch_storage(9)), (s_crhsh_phfg, hspf_scratch_storage(10)), &
         (s_crhsh_acidfg, hspf_scratch_storage(11)), (s_crhsh_dumz, hspf_scratch_storage(12)), &
         (s_crhsh_pflag, hspf_scratch_storage(14)), (s_crhsh_bflag, hspf_scratch_storage(25)), &
         (s_crhsh_dumy, hspf_scratch_storage(36)), (s_crhsh_pivl, hspf_scratch_storage(37)), &
         (s_crhsh_bivl, hspf_scratch_storage(38)), (s_crhsh_pyrend, hspf_scratch_storage(39)), &
         (s_crhsh_byrend, hspf_scratch_storage(40)), (s_crhsh_rchpfg, hspf_scratch_storage(41)), &
         (s_crhsh_rchbfg, hspf_scratch_storage(42)), (s_crhsh_uunits, hspf_scratch_storage(43)), &
         (s_crhsh_iunits, hspf_scratch_storage(44)), (s_crhsh_ounits, hspf_scratch_storage(45)), &
         (s_crhsh_punit, hspf_scratch_storage(46)), (s_crhsh_bunit, hspf_scratch_storage(48)), &
         (s_crhsh_messu, hspf_scratch_storage(50)), (s_crhsh_msgfl, hspf_scratch_storage(51)), &
         (s_crhsh_rchno, hspf_scratch_storage(52)), (s_crhsh_rchid, hspf_scratch_storage(53)), &
         (s_crhsh_delt, hspf_scratch_storage(58)), (s_crhsh_delt60, hspf_scratch_storage(59)), &
         (s_crhsh_delts, hspf_scratch_storage(60)), (s_crhsh_nday, hspf_scratch_storage(61)), &
         (s_crhsh_ndays, hspf_scratch_storage(73)), (s_crhsh_lkfg, hspf_scratch_storage(74)), &
         (s_crhsh_nexits, hspf_scratch_storage(75)), (s_crhsh_hrfg, hspf_scratch_storage(76)), &
         (s_crhsh_dayfg, hspf_scratch_storage(77)), (s_crhsh_stfg, hspf_scratch_storage(78)), &
         (s_crhsh_edayfg, hspf_scratch_storage(79)), (s_crhsh_emonfg, hspf_scratch_storage(80)), &
         (s_crhsh_epyrfg, hspf_scratch_storage(81)), (s_crhsh_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhsh_yr, hspf_scratch_storage(83)), (s_crhsh_mon, hspf_scratch_storage(84)), &
         (s_crhsh_day, hspf_scratch_storage(85)), (s_crhsh_hr, hspf_scratch_storage(86)), &
         (s_crhsh_min, hspf_scratch_storage(87)), (s_crhsh_ivl, hspf_scratch_storage(88)), &
         (s_crhsh_ivl1, hspf_scratch_storage(89)), (s_crhsh_pivlno, hspf_scratch_storage(90)), &
         (s_crhsh_bivlno, hspf_scratch_storage(91)), (s_crhsh_nxtmon, hspf_scratch_storage(92)), &
         (s_crhsh_spafp, hspf_scratch_storage(93)), (s_crhsh_spaknd, hspf_scratch_storage(94)), &
         (s_crhsh_spivl, hspf_scratch_storage(95)), (s_crhsh_spopno, hspf_scratch_storage(96)), &
         (s_crhsh_spout, hspf_scratch_storage(97)), (s_crhsh_spnund, hspf_scratch_storage(98)), &
         (s_crhsh_dumgen, hspf_scratch_storage(99)), (s_crhsh_dum1, hspf_scratch_storage(112)), &
         (s_crhsh_twid, hspf_scratch_storage(4594)), (s_crhsh_dum2, hspf_scratch_storage(4595)), &
         (s_crhsh_solrad, hspf_scratch_storage(14504)), (s_crhsh_dum3, hspf_scratch_storage(14505))&
         , &
         (s_crhsh_dsolar, hspf_scratch_storage(14509)), (s_crhsh_dum4, hspf_scratch_storage(14510))&
         , &
         (s_crhsh_shdfac, hspf_scratch_storage(14787)), (s_crhsh_dum5, hspf_scratch_storage(14788))&
         , &
         (s_crhsh_topfl, hspf_scratch_storage(22594)), (s_crhsh_vegfl, hspf_scratch_storage(22595))&
         , &
         (s_crhsh_nssp, hspf_scratch_storage(22596)), (s_crhsh_tsa, hspf_scratch_storage(22597)), &
         (s_crhsh_disl, hspf_scratch_storage(25597)), (s_crhsh_disr, hspf_scratch_storage(28097)), &
         (s_crhsh_widl, hspf_scratch_storage(30597)), (s_crhsh_widr, hspf_scratch_storage(33097)), &
         (s_crhsh_habsl, hspf_scratch_storage(35597)), (s_crhsh_habsr, hspf_scratch_storage(38097))&
         , &
         (s_crhsh_hdeml, hspf_scratch_storage(40597)), (s_crhsh_hdemr, hspf_scratch_storage(43097))&
         , &
         (s_crhsh_latdeg, hspf_scratch_storage(45597)), &
         (s_crhsh_londeg, hspf_scratch_storage(45598)), &
         (s_crhsh_lonstd, hspf_scratch_storage(45599)), (s_crhsh_denl, hspf_scratch_storage(45600))&
         , &
         (s_crhsh_denr, hspf_scratch_storage(48100)), (s_crhsh_nvpl, hspf_scratch_storage(50600)), &
         (s_crhsh_nvpr, hspf_scratch_storage(50850)), (s_crhsh_jday, hspf_scratch_storage(51100)), &
         (s_crhsh_latrad, hspf_scratch_storage(51101)), (s_crhsh_so, hspf_scratch_storage(51102)), &
         (s_crhsh_tsal, hspf_scratch_storage(51352)), (s_crhsh_tsar, hspf_scratch_storage(51602)), &
         (s_crhsh_skop, hspf_scratch_storage(51852)), (s_crhsh_vsal, hspf_scratch_storage(52102)), &
         (s_crhsh_vsar, hspf_scratch_storage(52352)), (s_crhsh_dlt1, hspf_scratch_storage(52602)), &
         (s_crhsh_dec, hspf_scratch_storage(52603)), (s_crhsh_hfdlt, hspf_scratch_storage(52604)), &
         (s_crhsh_df, hspf_scratch_storage(52605)), (s_crhsh_dumrch, hspf_scratch_storage(52606))
   EQUIVALENCE(s_crhsh_asvec, s_crhsh_hydrfg), (s_crhsh_unit, s_crhsh_uunits), (s_crhsh_timfg, &
         s_crhsh_hrfg), (s_crhsh_datim, s_crhsh_yr)
