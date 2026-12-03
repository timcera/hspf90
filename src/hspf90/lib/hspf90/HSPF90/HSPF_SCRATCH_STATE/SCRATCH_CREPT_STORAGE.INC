   ! CREPT.INC
   INTEGER :: s_crept_maxsrc, s_crept_maxcon, s_crept_maxtim, s_crept_maxacc
   PARAMETER(s_crept_maxsrc=99)
   PARAMETER(s_crept_maxcon=50)
   PARAMETER(s_crept_maxtim=500)
   PARAMETER(s_crept_maxacc=10000)
   INTEGER :: s_crept_title(15), s_crept_reptfl, s_crept_ncon, s_crept_nsrc, &
         s_crept_formfg, &
         s_crept_cwid, s_crept_pwid, s_crept_plin, s_crept_pcode, s_crept_pyrend, s_crept_reptno, &
         s_crept_msgfl, s_crept_messu, s_crept_ndays, s_crept_uunits, s_crept_nday(12), &
         s_crept_sdate(5), s_crept_trnkwd(7), s_crept_srched(5), s_crept_srctrc, s_crept_timhed(5), &
         s_crept_timtrc, s_crept_sttrfg, s_crept_srcid(5, s_crept_maxsrc), s_crept_conid(5, &
         s_crept_maxcon), s_crept_trncod(s_crept_maxcon), s_crept_sdig(s_crept_maxcon), &
         s_crept_decpla(s_crept_maxcon), s_crept_yr, s_crept_mon, s_crept_day, s_crept_hr, &
         s_crept_min, s_crept_ivl, s_crept_ivl1, s_crept_pivlno, s_crept_edayfg, s_crept_emonfg, &
         s_crept_epyrfg, s_crept_curtim, s_crept_mtim, s_crept_timlab(3, s_crept_maxtim), &
         s_crept_ifp(s_crept_maxcon, s_crept_maxsrc)
   REAL :: s_crept_delt, s_crept_accum(s_crept_maxacc)
   INTEGER :: s_crept_dumrep(575)
   INTEGER :: s_crept_asvec(1), s_crept_rptinf(9), s_crept_datim(5)

   PUBLIC :: &
         s_crept_maxsrc, s_crept_maxcon, s_crept_maxtim, s_crept_maxacc, s_crept_title, s_crept_reptfl, &
         s_crept_ncon, s_crept_nsrc, s_crept_formfg, s_crept_cwid, s_crept_pwid, s_crept_plin, s_crept_pcode, &
         s_crept_pyrend, s_crept_reptno, s_crept_msgfl, s_crept_messu, s_crept_ndays, s_crept_uunits, s_crept_nday, &
         s_crept_sdate, s_crept_trnkwd, s_crept_srched, s_crept_srctrc, s_crept_timhed, s_crept_timtrc, &
         s_crept_sttrfg, s_crept_srcid, s_crept_conid, s_crept_trncod, s_crept_sdig, s_crept_decpla, s_crept_ivl, &
         s_crept_ivl1, s_crept_pivlno, s_crept_edayfg, s_crept_emonfg, s_crept_epyrfg, s_crept_curtim, &
         s_crept_mtim, s_crept_timlab, s_crept_ifp, s_crept_delt, s_crept_accum, s_crept_rptinf, s_crept_datim

   EQUIVALENCE &
         (s_crept_title, hspf_scratch_storage(1)), (s_crept_reptfl, hspf_scratch_storage(16)), &
         (s_crept_ncon, hspf_scratch_storage(17)), (s_crept_nsrc, hspf_scratch_storage(18)), &
         (s_crept_formfg, hspf_scratch_storage(19)), (s_crept_cwid, hspf_scratch_storage(20)), &
         (s_crept_pwid, hspf_scratch_storage(21)), (s_crept_plin, hspf_scratch_storage(22)), &
         (s_crept_pcode, hspf_scratch_storage(23)), (s_crept_pyrend, hspf_scratch_storage(24)), &
         (s_crept_reptno, hspf_scratch_storage(25)), (s_crept_msgfl, hspf_scratch_storage(26)), &
         (s_crept_messu, hspf_scratch_storage(27)), (s_crept_ndays, hspf_scratch_storage(28)), &
         (s_crept_uunits, hspf_scratch_storage(29)), (s_crept_nday, hspf_scratch_storage(30)), &
         (s_crept_sdate, hspf_scratch_storage(42)), (s_crept_trnkwd, hspf_scratch_storage(47)), &
         (s_crept_srched, hspf_scratch_storage(54)), (s_crept_srctrc, hspf_scratch_storage(59)), &
         (s_crept_timhed, hspf_scratch_storage(60)), (s_crept_timtrc, hspf_scratch_storage(65)), &
         (s_crept_sttrfg, hspf_scratch_storage(66)), (s_crept_srcid, hspf_scratch_storage(67)), &
         (s_crept_conid, hspf_scratch_storage(562)), (s_crept_trncod, hspf_scratch_storage(812)), &
         (s_crept_sdig, hspf_scratch_storage(862)), (s_crept_decpla, hspf_scratch_storage(912)), &
         (s_crept_delt, hspf_scratch_storage(962)), (s_crept_yr, hspf_scratch_storage(963)), &
         (s_crept_mon, hspf_scratch_storage(964)), (s_crept_day, hspf_scratch_storage(965)), &
         (s_crept_hr, hspf_scratch_storage(966)), (s_crept_min, hspf_scratch_storage(967)), &
         (s_crept_ivl, hspf_scratch_storage(968)), (s_crept_ivl1, hspf_scratch_storage(969)), &
         (s_crept_pivlno, hspf_scratch_storage(970)), (s_crept_edayfg, hspf_scratch_storage(971)), &
         (s_crept_emonfg, hspf_scratch_storage(972)), (s_crept_epyrfg, hspf_scratch_storage(973)), &
         (s_crept_curtim, hspf_scratch_storage(974)), (s_crept_mtim, hspf_scratch_storage(975)), &
         (s_crept_timlab, hspf_scratch_storage(976)), (s_crept_accum, hspf_scratch_storage(2476)), &
         (s_crept_ifp, hspf_scratch_storage(12476)), (s_crept_dumrep, hspf_scratch_storage(17426))
   EQUIVALENCE(s_crept_asvec, s_crept_title(1)), (s_crept_rptinf, s_crept_reptfl), (s_crept_datim, &
         s_crept_yr)
