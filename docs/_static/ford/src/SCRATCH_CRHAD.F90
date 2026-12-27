MODULE hspf_scratch_crhad_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHAD_STORAGE.INC'
END MODULE hspf_scratch_crhad_storage

MODULE hspf_scratch_crhad
   USE hspf_scratch_crhad_storage, ONLY: &
         adfg => s_crhad_adfg, &
         crrat => s_crhad_crrat, &
         datim => s_crhad_datim, &
         delts => s_crhad_delts, &
         eovol => s_crhad_eovol, &
         erovol => s_crhad_erovol, &
         hydrfg => s_crhad_hydrfg, &
         ivl1 => s_crhad_ivl1, &
         ks => s_crhad_ks, &
         messu => s_crhad_messu, &
         msgfl => s_crhad_msgfl, &
         nexits => s_crhad_nexits, &
         o => s_crhad_o, &
         ofp => s_crhad_ofp, &
         os => s_crhad_os, &
         rchno => s_crhad_rchno, &
         ro => s_crhad_ro, &
         ros => s_crhad_ros, &
         sovol => s_crhad_sovol, &
         srovol => s_crhad_srovol, &
         uunits => s_crhad_uunits, &
         vol => s_crhad_vol, &
         volfp => s_crhad_volfp, &
         vols => s_crhad_vols
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         adfg, crrat, datim, delts, eovol, erovol, hydrfg, ivl1, ks, messu, msgfl, nexits, o, ofp&
         , os, rchno, ro, &
         ros, sovol, srovol, uunits, vol, volfp, vols
END MODULE hspf_scratch_crhad
