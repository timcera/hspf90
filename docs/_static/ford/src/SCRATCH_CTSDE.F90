MODULE hspf_scratch_ctsde_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSDE_STORAGE.INC'
END MODULE hspf_scratch_ctsde_storage

MODULE hspf_scratch_ctsde

   USE hspf_scratch_ctsde_storage, ONLY: &
         asvec => s_ctsde_asvec, &
         dummy => s_ctsde_dummy, &
         dumx => s_ctsde_dumx, &
         fds => s_ctsde_fds, &
         filesz => s_ctsde_filesz, &
         freesp => s_ctsde_freesp, &
         reclg => s_ctsde_reclg, &
         tdds => s_ctsde_tdds, &
         tdfrec => s_ctsde_tdfrec, &
         tdlrec => s_ctsde_tdlrec, &
         tdsize => s_ctsde_tdsize, &
         tlblsz => s_ctsde_tlblsz, &
         totds => s_ctsde_totds, &
         tssdes => s_ctsde_tssdes, &
         tsstyp => s_ctsde_tsstyp

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: asvec, dummy, dumx, fds, filesz, freesp, reclg, tdds, tdfrec, tdlrec, tdsize, tlblsz, &
         totds, tssdes, &
         tsstyp

END MODULE hspf_scratch_ctsde
