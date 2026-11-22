SUBROUTINE vmovcr(Irp, Icp)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER :: IVunit
   LOGICAL :: LAnsi, LCrt, LFirst
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Irp
   INTEGER, INTENT(IN) :: Icp
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: c
   CHARACTER(1), DIMENSION(2), SAVE :: cc, cr
   INTEGER :: i, ic, ir, jc, jr
   LOGICAL :: labs
   EXTERNAL chrwt
   !
   ! End of declarations
   !

   !     MOVE CURSOR TO SPECIFIED SCREEN COORDINATES FOR ANSI TERMINAL

   ! ------
   ! ------ If IRP and/or ICP are biased by 1000 this is a relative
   ! ------ movement upward or left of current position.
   ! ------ If biased by 2000 relative movement down or right.
   ! ------
   ! ------ Both should be biased or both un-biased.
   ! ------ If not, the unbiased value will override and the
   ! ------ relative value will be set to 1, and an absolute move done.
   ! ------
   DATA cr/"A", "B"/
   DATA cc/"D", "C"/

   ir = mod(Irp, 1000)
   ic = mod(Icp, 1000)
   jr = Irp / 1000
   jc = Icp / 1000
   IF (jr + jc == 0) THEN
      labs = .TRUE.
   ELSE IF (jr == 0 .AND. jc/=0) THEN
      labs = .TRUE.
      ic = 1
   ELSE IF (jr/=0 .AND. jc == 0) THEN
      labs = .TRUE.
      ir = 1
   ELSE
      labs = .FALSE.
   END IF
   IF (.NOT.(LAnsi)) THEN
      CALL chrwt(IVunit, char(13), 1)
      DO i = 1, 1
         CALL chrwt(IVunit, char(0), 1)
      END DO
      CALL chrwt(IVunit, char(10), 1)
      DO i = 1, 1
         CALL chrwt(IVunit, char(0), 1)
      END DO
   ELSE IF (labs) THEN
      WRITE(c, 99001) char(27), ir, ic
      99001 FORMAT(a1, "[", i2.2, ";", i2.2, "H")
      CALL chrwt(IVunit, c, 8)
   ELSE
      WRITE(c, 99002) char(27), ir, cr(jr)
      IF (ir > 0) CALL chrwt(IVunit, c, 5)
      WRITE(c, 99002) char(27), ic, cc(jc)
      IF (ic > 0) CALL chrwt(IVunit, c, 5)
      !     ELSE IF ( LCRT ) THEN
      !     I = IR * 256 + IC
      !     CALL GIOPLW ( IVUNIT, '10, I, 1, IST )
   END IF
   99002 FORMAT(a1, "[", i2.2, a1)
END SUBROUTINE vmovcr
