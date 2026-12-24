PROGRAM test_scratch_aliases
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_state, ONLY: ipad, pad, dppad, direct_workspace => s_cwork_wrkspa, &
                                 direct_title => s_cdisp_title
   USE hspf_scratch_base, ONLY: base_ipad => ipad, base_pad => pad, base_dppad => dppad
   USE hspf_scratch_cdisp, ONLY: title, data
   USE hspf_tss_scratch_state, ONLY: amode, xold, tss_pad => pad, ipad
   USE hspf_scratch_cwork, ONLY: wrkspa
   USE hspf_scratch_crhhd, ONLY: vol, volume
   IMPLICIT NONE(TYPE, EXTERNAL)
   VOLATILE :: ipad, pad, dppad, direct_workspace, direct_title, base_ipad, base_pad, base_dppad
   VOLATILE :: title, data, amode, xold, wrkspa, vol, volume

   IF (storage_size(ipad(1)) /= 32 .OR. storage_size(pad(1)) /= 32 .OR. &
         storage_size(dppad(1)) /= 64) ERROR STOP "Unexpected scratch storage sizes"

   title(1) = 12345
   IF (amode /= 12345 .OR. ipad(1) /= 12345 .OR. base_ipad(1) /= 12345 .OR. &
         direct_title(1) /= 12345) THEN
      ERROR STOP "Integer views do not alias"
   END IF
   amode = -23456
   IF (title(1) /= -23456 .OR. ipad(1) /= -23456) ERROR STOP "Integer views do not alias in reverse"

   data(2, 1) = 12.5
   IF (xold(2) /= 12.5 .OR. pad(224) /= 12.5 .OR. base_pad(224) /= 12.5 .OR. &
         tss_pad(224) /= 12.5) THEN
      ERROR STOP "Real array views do not alias"
   END IF
   xold(2) = -7.25
   IF (data(2, 1) /= -7.25 .OR. pad(224) /= -7.25) THEN
      ERROR STOP "Real array views do not alias in reverse"
   END IF

   vol = 42.25_REAL64
   IF (volume(1) /= 42.25_REAL64 .OR. dppad(1939) /= 42.25_REAL64 .OR. &
         base_dppad(1939) /= 42.25_REAL64) THEN
      ERROR STOP "Double-precision views do not alias"
   END IF
   IF (ANY(ipad(3877:3878) /= TRANSFER(vol, [0, 0]))) THEN
      ERROR STOP "Double and integer views do not alias"
   END IF
   dppad(1939) = -13.5_REAL64
   IF (vol /= -13.5_REAL64 .OR. volume(1) /= -13.5_REAL64) THEN
      ERROR STOP "Double-precision views do not alias in reverse"
   END IF

   wrkspa(1, 1) = 31415
   IF (ipad(500001) /= 31415) ERROR STOP "Workspace start does not alias"
   ipad(518000) = -27182
   IF (wrkspa(50, 360) /= -27182) ERROR STOP "Workspace offset does not alias"
   wrkspa(50, 200000) = 16180
   IF (direct_workspace(50, 200000) /= 16180) ERROR STOP "Workspace end does not alias"
END PROGRAM test_scratch_aliases
