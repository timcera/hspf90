MODULE hspf_scratch_crhsh_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHSH_STORAGE.INC'
END MODULE hspf_scratch_crhsh_storage

MODULE hspf_scratch_crhsh
   USE hspf_scratch_crhsh_storage, ONLY: &
         day => s_crhsh_day, &
         dayfg => s_crhsh_dayfg, &
         dec => s_crhsh_dec, &
         denl => s_crhsh_denl, &
         denr => s_crhsh_denr, &
         df => s_crhsh_df, &
         disl => s_crhsh_disl, &
         disr => s_crhsh_disr, &
         dlt1 => s_crhsh_dlt1, &
         dsolar => s_crhsh_dsolar, &
         habsl => s_crhsh_habsl, &
         habsr => s_crhsh_habsr, &
         hdeml => s_crhsh_hdeml, &
         hdemr => s_crhsh_hdemr, &
         hfdlt => s_crhsh_hfdlt, &
         hr => s_crhsh_hr, &
         jday => s_crhsh_jday, &
         latdeg => s_crhsh_latdeg, &
         latrad => s_crhsh_latrad, &
         londeg => s_crhsh_londeg, &
         lonstd => s_crhsh_lonstd, &
         messu => s_crhsh_messu, &
         mon => s_crhsh_mon, &
         msgfl => s_crhsh_msgfl, &
         mxpl => s_crhsh_mxpl, &
         mxsp => s_crhsh_mxsp, &
         nssp => s_crhsh_nssp, &
         nvpl => s_crhsh_nvpl, &
         nvpr => s_crhsh_nvpr, &
         rchno => s_crhsh_rchno, &
         shdfac => s_crhsh_shdfac, &
         skop => s_crhsh_skop, &
         so => s_crhsh_so, &
         solrad => s_crhsh_solrad, &
         topfl => s_crhsh_topfl, &
         tsa => s_crhsh_tsa, &
         tsal => s_crhsh_tsal, &
         tsar => s_crhsh_tsar, &
         twid => s_crhsh_twid, &
         uunits => s_crhsh_uunits, &
         vegfl => s_crhsh_vegfl, &
         vsal => s_crhsh_vsal, &
         vsar => s_crhsh_vsar, &
         widl => s_crhsh_widl, &
         widr => s_crhsh_widr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         day, dayfg, dec, denl, denr, df, disl, disr, dlt1, dsolar, habsl, habsr, hdeml, hdemr, &
         hfdlt, hr, jday, &
         latdeg, latrad, londeg, lonstd, messu, mon, msgfl, mxpl, mxsp, nssp, nvpl, nvpr, rchno, &
         shdfac, skop, so, &
         solrad, topfl, tsa, tsal, tsar, twid, uunits, vegfl, vsal, vsar, widl, widr
END MODULE hspf_scratch_crhsh
