MODULE hec_zdssiz_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     DSS integer values common block

   INTEGER(KIND=INT32) :: ipbadd, ipnbin(nbsize), info(100), izero, ipass(3)
   REAL :: info_real(100)
   EQUIVALENCE(info, info_real)

   INTEGER :: ihash, jpnbin, &
         nppwrd, npmwrd, iploop, irenam, irntyp, ibver, jtagfl, &
         itype, ihsize, iprec
   !     ---------------------------------------
   DATA IHsize/0/

   DATA IPrec/0/

   DATA IZero/0/

   PUBLIC :: &
         ipbadd, ipnbin, info, izero, ipass, info_real, ihash, jpnbin, nppwrd, npmwrd, iploop, &
         irenam, irntyp, &
         ibver, jtagfl, itype, ihsize, iprec
END MODULE hec_zdssiz_state
