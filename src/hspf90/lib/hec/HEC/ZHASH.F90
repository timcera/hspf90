SUBROUTINE zhash(Cpath, Npath, Max, Ihash)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(IN) :: Max
   INTEGER, INTENT(OUT) :: Ihash
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: ct
   INTEGER :: i, ibit, ibyte, ic, ihave, imove, ineed, it, itp, nt
   INTEGER(KIND=INT32) :: i2
   INTEGER(KIND=INT32), SAVE :: ib
   INTEGER, DIMENSION(0:13), SAVE :: isize
   !
   ! End of declarations
   !

   !     Written by Art Pabst at HEC, 1988.

   !     INTEGER*6 I2, IB

   !ADD C.ZDSSMZ

   DATA isize/1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192/
   ! ------          0,1,2,3, 4, 5, 6,  7,  8,  9,  10,  11,  12,  13
   DATA ib/256/

   ibyte = 0

   DO i = 9, 13
      IF (Max <= isize(i)) THEN
         ibit = i
         GOTO 100
      END IF
   END DO
   !     Should never get here
   ibit = i

   ! ------ FIND NUMBER OF CHARACTERS THAT INCLUDE FULL NUMBER OF GROUPS
   ! ------ This rounds up to full number of 8 bit char to process when
   ! ------ you treat them in IBIT chunks !
   ! ------ String will be blank filled for any spill-over beyound end.

   100 nt = (Npath * 8 - 1) / ibit + 1
   nt = (nt * ibit - 1) / 8 + 1
   ct = Cpath(1:Npath)
   ct(Npath + 1:Npath + 2) = char(0) // char(0)

   it = 0
   i2 = 0
   ineed = ibit
   ihave = 0
   Loop_1_1: DO

      ! ------ GET A GROUP OF BITS

      IF (ihave > 0) THEN
         imove = min(ineed, ihave)
         ! ------ MULT BY POWER OF TWO TO CAUSE LEFT SHIFT
         i2 = i2 * isize(imove)
         ineed = ineed - imove
         ihave = ihave - imove
         IF (ineed <= 0) THEN
            itp = i2 / 256
            !     I2 = MOD2 ( I2, IB )
            i2 = mod(i2, ib)

            ! ------ Use Exclusive OR to form value

            it = ieor(it, itp)
            ineed = ibit
         END IF
      END IF

      ! ------ REFILL A CHARACTER

      IF (ihave <= 0) THEN
         ibyte = ibyte + 1
         IF (ibyte > nt) THEN

            !     All Done
            Ihash = mod(it, Max) + 1

            IF (MLevel >= 12) WRITE(MUnit, 99001) Max, Ihash, Cpath(1:Npath)
            99001 FORMAT(t8, "-----DSS---Debug:  Exit ZHASH;", /, t12, "Maximum Hash:", i6, &
                  ",  Computed Hash:", i6, /, t12, "Path: ", a)
            EXIT Loop_1_1
         ELSE
            ic = ichar(ct(ibyte:ibyte))
            i2 = i2 + ic
            ihave = 8
         END IF
         ! ------
      END IF
   END DO Loop_1_1

END SUBROUTINE zhash
