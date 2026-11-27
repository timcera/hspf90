MODULE hspf_scratch_cpltg
   USE hspf_scratch_state, ONLY: &
         asvec => s_cpltg_asvec, &
         code => s_cpltg_code, &
         currec => s_cpltg_currec, &
         cuvdat => s_cpltg_cuvdat, &
         datim => s_cpltg_datim, &
         day => s_cpltg_day, &
         delt => s_cpltg_delt, &
         duma => s_cpltg_duma, &
         dumplt => s_cpltg_dumplt, &
         glabl => s_cpltg_glabl, &
         hr => s_cpltg_hr, &
         ivl => s_cpltg_ivl, &
         ivl1 => s_cpltg_ivl1, &
         ivlin => s_cpltg_ivlin, &
         lablfg => s_cpltg_lablfg, &
         messu => s_cpltg_messu, &
         min => s_cpltg_min, &
         mnfp => s_cpltg_mnfp, &
         mon => s_cpltg_mon, &
         msgfl => s_cpltg_msgfl, &
         ncurv => s_cpltg_ncurv, &
         nday => s_cpltg_nday, &
         ndays => s_cpltg_ndays, &
         nmn => s_cpltg_nmn, &
         npt => s_cpltg_npt, &
         pivl => s_cpltg_pivl, &
         pivlno => s_cpltg_pivlno, &
         pivltm => s_cpltg_pivltm, &
         plotfl => s_cpltg_plotfl, &
         pltflg => s_cpltg_pltflg, &
         pltinf => s_cpltg_pltinf, &
         pltno => s_cpltg_pltno, &
         ptfp => s_cpltg_ptfp, &
         pyrend => s_cpltg_pyrend, &
         scale => s_cpltg_scale, &
         spafp => s_cpltg_spafp, &
         spaknd => s_cpltg_spaknd, &
         spivl => s_cpltg_spivl, &
         spnund => s_cpltg_spnund, &
         spopno => s_cpltg_spopno, &
         spout => s_cpltg_spout, &
         stfg => s_cpltg_stfg, &
         thresh => s_cpltg_thresh, &
         title => s_cpltg_title, &
         typefg => s_cpltg_typefg, &
         uunits => s_cpltg_uunits, &
         val => s_cpltg_val, &
         ylabl => s_cpltg_ylabl, &
         ymax => s_cpltg_ymax, &
         ymin => s_cpltg_ymin, &
         yr => s_cpltg_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & asvec, code, currec, cuvdat, datim, day, delt, duma, &
         & dumplt, glabl, hr, ivl, ivl1, ivlin, lablfg, messu, &
         & min, mnfp, mon, msgfl, ncurv, nday, ndays, nmn, &
         & npt, pivl, pivlno, pivltm, plotfl, pltflg, pltinf, pltno, &
         & ptfp, pyrend, scale, spafp, spaknd, spivl, spnund, spopno, &
         & spout, stfg, thresh, title, typefg, uunits, val, ylabl, &
         & ymax, ymin, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cpltg
