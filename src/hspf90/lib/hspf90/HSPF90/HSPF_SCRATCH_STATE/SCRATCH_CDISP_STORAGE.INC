   ! CDISP.INC
   INTEGER :: s_cdisp_title(7), s_cdisp_tran(1), s_cdisp_pivl, s_cdisp_digit1, s_cdisp_file1, &
         s_cdisp_pyrfg, s_cdisp_digit2, s_cdisp_file2, s_cdisp_pyrend, s_cdisp_duma(13), &
         s_cdisp_uunits, s_cdisp_pshfg, s_cdisp_pdelt, s_cdisp_nivl, s_cdisp_dispno, &
         s_cdisp_nday(12), s_cdisp_trncod, s_cdisp_msgfl, s_cdisp_messu, s_cdisp_fmt1(16), &
         s_cdisp_fmt2(30), s_cdisp_fmt3(30), s_cdisp_fmt4(30), s_cdisp_fmt5(30), &
         s_cdisp_months(2, 12), s_cdisp_ivlday, s_cdisp_hrspan(2), s_cdisp_daspan(2), &
         s_cdisp_mnspan(2), s_cdisp_yr, s_cdisp_mon, s_cdisp_day, s_cdisp_hr, s_cdisp_min, &
         s_cdisp_ivl, s_cdisp_ivl1, s_cdisp_ndays, s_cdisp_pivlno, s_cdisp_nxtmon, s_cdisp_hrfg, &
         s_cdisp_dayfg, s_cdisp_edayfg, s_cdisp_emonfg, s_cdisp_epyrfg, s_cdisp_ifp
   REAL :: s_cdisp_blankr, s_cdisp_stval, s_cdisp_delt, s_cdisp_a, s_cdisp_b, s_cdisp_thrsh1, &
         s_cdisp_thrsh2, s_cdisp_data(60, 31), s_cdisp_dyval(31, 12)
   INTEGER :: s_cdisp_dumdis(15530)
   INTEGER :: s_cdisp_asvec(1), s_cdisp_info1(15), s_cdisp_datim(5)
   REAL :: s_cdisp_info2(4)

   PUBLIC :: &
         s_cdisp_title, s_cdisp_tran, s_cdisp_pivl, s_cdisp_digit1, s_cdisp_file1, s_cdisp_pyrfg, s_cdisp_digit2, &
         s_cdisp_file2, s_cdisp_pyrend, s_cdisp_uunits, s_cdisp_pshfg, s_cdisp_pdelt, s_cdisp_nivl, s_cdisp_dispno, &
         s_cdisp_nday, s_cdisp_trncod, s_cdisp_msgfl, s_cdisp_messu, s_cdisp_fmt1, s_cdisp_fmt2, s_cdisp_fmt3, &
         s_cdisp_fmt4, s_cdisp_fmt5, s_cdisp_months, s_cdisp_ivlday, s_cdisp_hrspan, s_cdisp_daspan, &
         s_cdisp_mnspan, s_cdisp_mon, s_cdisp_day, s_cdisp_hr, s_cdisp_min, s_cdisp_ivl, s_cdisp_ivl1, &
         s_cdisp_ndays, s_cdisp_pivlno, s_cdisp_nxtmon, s_cdisp_hrfg, s_cdisp_dayfg, s_cdisp_edayfg, &
         s_cdisp_emonfg, s_cdisp_epyrfg, s_cdisp_ifp, s_cdisp_blankr, s_cdisp_stval, s_cdisp_delt, s_cdisp_a, &
         s_cdisp_b, s_cdisp_thrsh1, s_cdisp_data, s_cdisp_dyval, s_cdisp_info1, s_cdisp_datim, s_cdisp_info2

   EQUIVALENCE &
         (s_cdisp_title, hspf_scratch_storage(1)), (s_cdisp_tran, hspf_scratch_storage(8)), &
         (s_cdisp_pivl, hspf_scratch_storage(9)), (s_cdisp_digit1, hspf_scratch_storage(10)), &
         (s_cdisp_file1, hspf_scratch_storage(11)), (s_cdisp_pyrfg, hspf_scratch_storage(12)), &
         (s_cdisp_digit2, hspf_scratch_storage(13)), (s_cdisp_file2, hspf_scratch_storage(14)), &
         (s_cdisp_pyrend, hspf_scratch_storage(15)), (s_cdisp_duma, hspf_scratch_storage(16)), &
         (s_cdisp_uunits, hspf_scratch_storage(29)), (s_cdisp_pshfg, hspf_scratch_storage(30)), &
         (s_cdisp_pdelt, hspf_scratch_storage(31)), (s_cdisp_nivl, hspf_scratch_storage(32)), &
         (s_cdisp_dispno, hspf_scratch_storage(33)), (s_cdisp_nday, hspf_scratch_storage(34)), &
         (s_cdisp_trncod, hspf_scratch_storage(46)), (s_cdisp_msgfl, hspf_scratch_storage(47)), &
         (s_cdisp_messu, hspf_scratch_storage(48)), (s_cdisp_fmt1, hspf_scratch_storage(49)), &
         (s_cdisp_fmt2, hspf_scratch_storage(65)), (s_cdisp_fmt3, hspf_scratch_storage(95)), &
         (s_cdisp_fmt4, hspf_scratch_storage(125)), (s_cdisp_fmt5, hspf_scratch_storage(155)), &
         (s_cdisp_months, hspf_scratch_storage(185)), (s_cdisp_ivlday, hspf_scratch_storage(209)), &
         (s_cdisp_hrspan, hspf_scratch_storage(210)), (s_cdisp_daspan, hspf_scratch_storage(212)), &
         (s_cdisp_mnspan, hspf_scratch_storage(214)), (s_cdisp_blankr, hspf_scratch_storage(216)), &
         (s_cdisp_stval, hspf_scratch_storage(217)), (s_cdisp_delt, hspf_scratch_storage(218)), &
         (s_cdisp_a, hspf_scratch_storage(219)), (s_cdisp_b, hspf_scratch_storage(220)), &
         (s_cdisp_thrsh1, hspf_scratch_storage(221)), (s_cdisp_thrsh2, hspf_scratch_storage(222)), &
         (s_cdisp_data, hspf_scratch_storage(223)), (s_cdisp_dyval, hspf_scratch_storage(2083)), &
         (s_cdisp_yr, hspf_scratch_storage(2455)), (s_cdisp_mon, hspf_scratch_storage(2456)), &
         (s_cdisp_day, hspf_scratch_storage(2457)), (s_cdisp_hr, hspf_scratch_storage(2458)), &
         (s_cdisp_min, hspf_scratch_storage(2459)), (s_cdisp_ivl, hspf_scratch_storage(2460)), &
         (s_cdisp_ivl1, hspf_scratch_storage(2461)), (s_cdisp_ndays, hspf_scratch_storage(2462)), &
         (s_cdisp_pivlno, hspf_scratch_storage(2463)), (s_cdisp_nxtmon, hspf_scratch_storage(2464))&
         , &
         (s_cdisp_hrfg, hspf_scratch_storage(2465)), (s_cdisp_dayfg, hspf_scratch_storage(2466)), &
         (s_cdisp_edayfg, hspf_scratch_storage(2467)), (s_cdisp_emonfg, hspf_scratch_storage(2468))&
         , &
         (s_cdisp_epyrfg, hspf_scratch_storage(2469)), (s_cdisp_ifp, hspf_scratch_storage(2470)), &
         (s_cdisp_dumdis, hspf_scratch_storage(2471))
   EQUIVALENCE(s_cdisp_asvec, s_cdisp_title(1)), (s_cdisp_info1, s_cdisp_title(1)), (s_cdisp_info2, &
         s_cdisp_a), (s_cdisp_datim, s_cdisp_yr)
