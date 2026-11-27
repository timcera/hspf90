MODULE hspf_scratch_cdisp
   USE hspf_scratch_state, ONLY: &
         a => s_cdisp_a, &
         asvec => s_cdisp_asvec, &
         b => s_cdisp_b, &
         blankr => s_cdisp_blankr, &
         daspan => s_cdisp_daspan, &
         data => s_cdisp_data, &
         datim => s_cdisp_datim, &
         day => s_cdisp_day, &
         dayfg => s_cdisp_dayfg, &
         delt => s_cdisp_delt, &
         digit1 => s_cdisp_digit1, &
         digit2 => s_cdisp_digit2, &
         dispno => s_cdisp_dispno, &
         duma => s_cdisp_duma, &
         dumdis => s_cdisp_dumdis, &
         dyval => s_cdisp_dyval, &
         edayfg => s_cdisp_edayfg, &
         emonfg => s_cdisp_emonfg, &
         epyrfg => s_cdisp_epyrfg, &
         file1 => s_cdisp_file1, &
         file2 => s_cdisp_file2, &
         fmt1 => s_cdisp_fmt1, &
         fmt2 => s_cdisp_fmt2, &
         fmt3 => s_cdisp_fmt3, &
         fmt4 => s_cdisp_fmt4, &
         fmt5 => s_cdisp_fmt5, &
         hr => s_cdisp_hr, &
         hrfg => s_cdisp_hrfg, &
         hrspan => s_cdisp_hrspan, &
         ifp => s_cdisp_ifp, &
         info1 => s_cdisp_info1, &
         info2 => s_cdisp_info2, &
         ivl => s_cdisp_ivl, &
         ivl1 => s_cdisp_ivl1, &
         ivlday => s_cdisp_ivlday, &
         messu => s_cdisp_messu, &
         min => s_cdisp_min, &
         mnspan => s_cdisp_mnspan, &
         mon => s_cdisp_mon, &
         months => s_cdisp_months, &
         msgfl => s_cdisp_msgfl, &
         nday => s_cdisp_nday, &
         ndays => s_cdisp_ndays, &
         nivl => s_cdisp_nivl, &
         nxtmon => s_cdisp_nxtmon, &
         pdelt => s_cdisp_pdelt, &
         pivl => s_cdisp_pivl, &
         pivlno => s_cdisp_pivlno, &
         pshfg => s_cdisp_pshfg, &
         pyrend => s_cdisp_pyrend, &
         pyrfg => s_cdisp_pyrfg, &
         stval => s_cdisp_stval, &
         thrsh1 => s_cdisp_thrsh1, &
         thrsh2 => s_cdisp_thrsh2, &
         title => s_cdisp_title, &
         tran => s_cdisp_tran, &
         trncod => s_cdisp_trncod, &
         uunits => s_cdisp_uunits, &
         yr => s_cdisp_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         a, asvec, b, blankr, daspan, data, datim, day, &
         dayfg, delt, digit1, digit2, dispno, duma, dumdis, dyval, &
         edayfg, emonfg, epyrfg, file1, file2, fmt1, fmt2, fmt3, &
         fmt4, fmt5, hr, hrfg, hrspan, ifp, info1, info2, &
         ivl, ivl1, ivlday, messu, min, mnspan, mon, months, &
         msgfl, nday, ndays, nivl, nxtmon, pdelt, pivl, pivlno, &
         pshfg, pyrend, pyrfg, stval, thrsh1, thrsh2, title, tran, &
         trncod, uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cdisp
