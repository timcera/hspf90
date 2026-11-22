SUBROUTINE vansi(Idsp)
   IMPLICIT NONE
   !*** Start of declarations
   REAL :: Cmode, Cspec
   INTEGER :: iansi, ierasg, itek, Jdsp
   !*** End of declarations

   !      ************************************************************
   !      *                                                          *
   !      *    CONVERTED TO IBM PC:                                  *
   !      *                                                          *
   !      *      CONVERSION BY:  JIM FOSS                            *
   !      *      DATE COMPLETED: MAY 6, 1987                         *
   !      *                                                          *
   !      ************************************************************
   !     CHECK FOR TERMINAL TYPE
   !     SETUP FOR ANSI IF POSSIBLE - ELSE USE DUMB EQUIVALENT

   !     MODIFIED BY SPK - PUGNER 30SEP88 TO ALLOW FOR ALPHA TERMINALS
   !     THAT DON'T WANT ALL THE PAGE CLEAR DASHED LINES OUTPUT

   !     EXTERNAL CHAR
   !     CHARACTER*1 CHAR

   INTEGER, INTENT(IN) :: Idsp
   LOGICAL :: lexit
   LOGICAL :: LAnsi, LFirst, LCrt
   INTEGER :: IVunit
   COMMON /spkalf/ LSpkap
   LOGICAL :: LSpkap
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit

   CHARACTER(LEN=1) :: cec, cgs, cff, ccr, cnu

   DATA lexit/.FALSE./

   IF (.NOT.(LFirst)) GOTO 200
   !     CALL VANBK
   LFirst = .FALSE.
   GOTO 100

   ENTRY vinit(Jdsp)
   LSpkap = .FALSE.
   lexit = .TRUE.

   100 cnu = char(0)
   cec = char(27)
   cgs = char(29)
   cff = char(12)
   ccr = char(13)
   IF (lexit) THEN
      IF (Jdsp >= 0) IVunit = Jdsp
   ELSE
      IF (Idsp >= 0) IVunit = Idsp
   END IF
   ierasg = 0
   itek = 0
   LAnsi = .TRUE.
   iansi = 0
   !       CALL GSTRRG ( 'STM', CTRM, NTRM, ISTAT)
   LCrt = .FALSE.
   !     WRITE(3,*)' STM,NTRM ',NTRM,CTRM,ISTAT
   !       IF( CTRM(1:2) .EQ. '41' .OR. CTRM(1:2) .EQ. '42' ) THEN
   !         LANSI= .TRUE.
   !         CALL TINT2C ( 49, CV1, N1 )
   !         CALL TINT2C ( 32, CV2, N2 )
   !         IF( CTRM(3:4) .EQ. '09' ) CALL TINT2C (30,CV2,N2)
   !         CANSI(1:5)= CEC//'%!0'//CNU
   !         CANSI(6:12)= CEC//'KA'//CEC//'LV1'
   !         CANSI(13:22)=CEC//'LB'//CV1(1:2)//CEC//'LL'//CV2(1:2)
   !         CANSI(23:26)=CEC//'%!1'
   !         IANSI= 26
   !         CTEK(1:4) = CANSI(1:4)
   !         ITEK = 4
   !     IF(NTRM.GE.6.AND.(CTRM(5:6).EQ.'TG'.OR.CTRM(5:6).EQ.'VC')) THEN
   !         CANSI(26:26) = '2'
   !     ENDIF
   !         CERASG(1:4) = CANSI(1:4)
   !         CERASG(5:11) = CEC//'SV!0'//CEC//CFF
   !         IERASG = 11
   !       ELSE IF(CTRM(1:4) .EQ. 'TABG') THEN
   !         LANSI = .TRUE.
   !         CANSI(1:7)= CGS//CEC//'"0g'//CEC//'<'
   !         IANSI= 7
   !         CERASG(1:9)= CGS//CEC//CFF//CANSI(2:7)
   !         IERASG = 9
   !         CTEK(1:1) = CGS
   !         ITEK = 1
   !       ELSE IF(CTRM(1:3) .EQ. 'TAB') THEN
   !         LANSI = .TRUE.
   !         CANSI(1:2)= CEC//'<'
   !         IANSI= 2
   !       ELSE IF(CTRM(1:3) .EQ. 'HDS') THEN
   !         LANSI= .TRUE.
   !         IANSI= 8
   !         CANSI(1:8)=  CCR//CEC//'[0+|'//CEC//'<'
   !         CERASG(1:12)= CEC//'[0+z'//CEC//'[0+|'//CEC//'<'
   !         IERASG = 12
   !       ELSE IF (CTRM(1:2) .EQ. '86' ) THEN
   !         LCRT = .TRUE.
   !         LANSI = .FALSE.
   !       ELSE IF (CTRM(1:4) .EQ. 'ALP2') THEN
   !         LCRT = .FALSE.
   !         LANSI = .FALSE.
   !         LSPKAP = .TRUE.
   !       ELSE
   !         LANSI= .FALSE.
   !     CALL TRMTYP ( IVUNIT, CTYP )
   !     IF ( CTYP .EQ. 'CRT' ) LCRT = .TRUE.
   !       ENDIF
   IF (lexit) RETURN

   200 IF (LAnsi) THEN
      !        CALL CHRWT (IVUNIT,CANSI,IANSI)
      !CC      CALL VATT(0)
   END IF
   RETURN

   ENTRY verasg

   !     CALL CHRWT (IVUNIT, CERASG, IERASG)
   IF (LAnsi) CALL verase
   RETURN

   ENTRY vset(Cmode, Cspec)

   !     IF(LANSI) THEN
   !     IF(CMODE(1:3).EQ.'TEK') THEN
   !     CALL CHRWT (IVUNIT, CTEK, ITEK )

   !     ELSE IF ( CMODE(1:4) .EQ.'ANSI' ) THEN
   !     IF (  CTRM(1:2).EQ.'41'  .OR.  CTRM(1:2).EQ.'42' ) THEN
   !     IF(CSPEC(1:4).EQ.'ANSI') THEN
   !     CALL CHRWT (IVUNIT, CANSI, IANSI-1 )
   !     CALL CHRWT (IVUNIT, '1', 1 )
   !     ELSE IF (CSPEC(1:4).EQ.'EDIT' ) THEN
   !     CALL CHRWT (IVUNIT, CANSI, IANSI-1 )
   !     CALL CHRWT (IVUNIT, '2', 1 )
   !     ELSE
   !     CALL CHRWT ( IVUNIT, CANSI, IANSI )
   !     ENDIF
   !     ELSE
   !     CALL CHRWT ( IVUNIT, CANSI, IANSI )
   !     ENDIF
   !     ENDIF

   !     ENDIF
END SUBROUTINE vansi
BLOCKDATA vanbk
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER :: IVunit
   LOGICAL :: LAnsi, LCrt
   LOGICAL :: LFirst, LSpkap
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit
   COMMON /spkalf/ LSpkap
   !
   ! End of declarations
   !
   !  SUBROUTINE VANBK

   !  Block data to set common block words.

   DATA IVunit/ -1/
   DATA LFirst/.TRUE./
   DATA LSpkap/.FALSE./
   !  RETURN
END BLOCKDATA vanbk
