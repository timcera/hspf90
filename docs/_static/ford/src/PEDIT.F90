SUBROUTINE pedit
   USE hec_macro_state, ONLY: NEwind
   USE hec_pint_state, ONLY: npromt, &
         imxmcp
   USE hec_pchar_state, ONLY: imxmcp, &
         c133, &
         clbufm, &
         cline, &
         cpromt
   USE hec_pfiles_state, ONLY: isct, &
         imac
   USE hec_pnames_state, ONLY: cnamac
   USE hec_pnums_state, ONLY: iin, &
         idsp
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Local variable declarations
   !
   CHARACTER(6), SAVE :: ccmnds
   CHARACTER(7) :: cedcom
   CHARACTER(133) :: clocal
   CHARACTER(60) :: cprmzz
   CHARACTER(3) :: cyorn
   INTEGER :: i, ibindx, ibufln, iedcom, iend, ilines, iloop, istart, nc, nprmzz
   LOGICAL :: leof, lnew
   INTEGER, EXTERNAL :: nindx
   EXTERNAL chrlnb, pgtlin, pset
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PEDIT' CAN BE USED TO EDIT A MACRO FILE.
   !        THE COMMANDS ARE AS FOLLOWS:

   !          <I>NSERT  -- INSERT AFTER CURRENT LINE.
   !          <D>ELETE  -- DELETE CURRENT LINE (NOTE: A DELETE WHEN
   !                       CURRENT LINE IS "MACRO <NAME>" WILL ALLOW
   !                       YOU TO DELETE THE ENTIRE MACRO).
   !          <R>EPLACE -- REPLACE CURRENT LINE.
   !          <N>EXT    -- ADVANCE TO NEXT LINE (NOTE: A NEXT
   !                       PERFORMED ON THE "ENDMACRO" LINE WILL
   !                       BRING YOU TO THE BEGINNING OF THE MACRO).
   !          <F>INISH  -- FINISHED EDITING MACRO SO FILE TO THE
   !                       MACRO FILE WITH ANY CHANGES.

   !        NOTE: WHILE IN THE EDIT MODE, DEFINED FUNCTION KEYS ARE
   !        NOT EXPANDED.

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PFILES
   !ADD C.PNAMES
   !ADD C.PNUMS

   !     * after macro editting, the macro index is obselete - Alaric
   !       NEWIND - <T> rebuild the macro index

   DATA ccmnds/"IDRNPF"/

   cprmzz = CPromt
   nprmzz = NPromt

   lnew = .TRUE.
   !   ***
   !   ***
   !   ** SEARCH FOR MACRO
   !   ***
   REWIND ISct
   REWIND IMac
   100 READ(IMac, 99002, END=200) C133
   IF (C133(1:6) == "MACRO ") THEN
      istart = (nindx(C133(6:), " ") + 5)
      iend = (index(C133(istart:), " ") + istart - 1)
      IF (C133(istart:iend) == CNamac) THEN
         !   ***
         !   ***
         !   ** FOUND IT, SO SAVE IN MACRO BUFFER
         !   ***
         lnew = .FALSE.
         iloop = 1
         CLbufm(iloop) = C133
         iloop = iloop + 1
         DO
            READ(IMac, 99002, END=200) C133
            IF (iloop > (IMXMCP + 2)) THEN
               WRITE(IDsp, 99001) IMXMCP
               RETURN
            END IF
            IF (C133(1:9) == "ENDMACRO ") THEN
               CLbufm(iloop) = C133
               ibufln = iloop
               GOTO 200
            END IF
            CLbufm(iloop) = C133
            !   ***
            !   ***
            !   ** FREEZE IMAC AND ISCT WHERE THEY ARE AND EDIT THE EXISTING MACRO.
            !   ***
            iloop = iloop + 1
         END DO
      END IF
   END IF
   !   ***
   !   ***
   !   ** WRITE LINE
   !   ***
   CALL chrlnb(C133, nc)
   WRITE(ISct, 99002) C133(1:nc + 1)
   GOTO 100
   !   ***
   !   ***
   !   ** WRITE STATUS MESSAGE.
   !   ***
   200 IF (.NOT.lnew) THEN
      WRITE(IDsp, 99003) " ** EDITING AN EXISTING MACRO..."
   ELSE
      WRITE(IDsp, 99003) " ** EDITING A NEW MACRO..."
      CLbufm(1) = "MACRO " // CNamac
      CLbufm(2) = "ENDMACRO "
   END IF

   ibindx = 1
   IF (lnew) THEN
      ilines = 2
   ELSE
      ilines = ibufln
   END IF
   300 Loop_1_1: DO
      !   ***
      !   ***
      !   ** PRINT CURRENT LINE
      !   ***
      WRITE(IDsp, *)
      CALL chrlnb(CLbufm(ibindx), nc)
      WRITE(IDsp, *) CLbufm(ibindx)(1:nc + 1)
      !     WRITE(IDSP,301) CLBUFM( IBINDX )(1:NC+1)
      99004 FORMAT(/, 1X, a)
      !   ***
      !   ***
      !   ** GET EDIT COMMAND AND BRANCH ACCORDINGLY
      !   ***
      !------
      CALL pset("PROM", "Insert, Delete, Replace, Next, Print, or Finish? ", 49)
      CALL pgtlin(leof)
      cedcom = CLine
      !------
      !C    CALL ANREAD( IIN,
      !C   &  '<I>NSERT, <D>ELETE, <R>EPLACE, <N>EXT, <P>RINT, OR <F>INISH? ',
      !C   &   61, CEDCOM, INUMCH )
      iedcom = index(ccmnds, cedcom(1:1))
      IF (iedcom/=0) THEN
         SELECT CASE (iedcom)
         CASE (1)
            !   ***
            !   ***
            !   ** HERE FOR <I>NSERT-ING.
            !   ***
            IF (ilines == (IMXMCP + 2)) THEN
               WRITE(IDsp, 99001) IMXMCP
            ELSE IF (ibindx == ilines) THEN
               WRITE(IDsp, 99002) " ** CANNOT INSERT AT THIS LINE"
            ELSE
               DO i = ilines, (ibindx + 1), -1
                  CLbufm(i + 1) = CLbufm(i)
               END DO
               ilines = ilines + 1
               ibindx = ibindx + 1
               !------
               CALL pset("PROM", "I> ", 3)
               CALL pgtlin(leof)
               clocal = CLine
               !------
               !C       READ(IIN, 101, ERR=8000) CLOCAL
               CLbufm(ibindx) = clocal
            END IF
            CYCLE
         CASE (2)
            !   ***
            !   ***
            !   ** HERE FOR <D>ELETE-ING.
            !   ***
            IF (ibindx == 1) THEN
               !------
               CALL pset("PROM", "Do you wish to DELETE macro " // CNamac // "? ", 38)
               CALL pgtlin(leof)
               cyorn = CLine
               !------
               !C       CALL ANREAD( IIN, 'DO YOU WISH TO DELETE MACRO '//CNAMAC//'? ',
               !C   &                38, CYORN, INUMCH )
               IF (cyorn(1:1) == "Y") GOTO 500
            ELSE IF (ibindx == ilines) THEN
               WRITE(IDsp, 99002) " ** CANNOT DELETE THIS LINE"
            ELSE
               DO i = ibindx, (ilines - 1)
                  CLbufm(i) = CLbufm(i + 1)
               END DO
               ilines = ilines - 1
            END IF
            CYCLE
         CASE (3)
            !   ***
            !   ***
            !   ** HERE FOR <R>EPLACE-ING.
            !   ***
            IF ((ibindx == 1) .OR. (ibindx == ilines)) THEN
               WRITE(IDsp, 99002) " ** CANNOT REPLACE THIS LINE"
            ELSE
               !------
               CALL pset("PROM", "I> ", 3)
               CALL pgtlin(leof)
               clocal = CLine
               !------
               READ(IIn, 99002, ERR=400) clocal
               CLbufm(ibindx) = clocal
            END IF
            CYCLE
         CASE (4)
            !   ***
            !   ***
            !   ** HERE FOR <N>EXT-LINE.
            !   ***
            IF (ibindx == ilines) THEN
               ibindx = 1
            ELSE
               ibindx = ibindx + 1
            END IF
            CYCLE
         CASE (5)
            !   ***
            !   ***
            !   ** HERE FOR <P>RINT-ING.
            !   ***
            WRITE(IDsp, 99005)
            99005 FORMAT(/)
            DO i = 1, ilines
               CALL chrlnb(CLbufm(i), nc)
               WRITE(IDsp, *) CLbufm(i)(1:nc + 1)
               !        WRITE(IDSP,5060) CLBUFM( I )(1:NC+1)
            END DO
            99006 FORMAT(1X, a)
            CYCLE
         CASE (6)
            !   ***
            !   ***
            !   ** HERE FOR <F>INISH-ING.
            !   ***
            DO i = 1, ilines
               CALL chrlnb(CLbufm(i), nc)
               WRITE(ISct, 99002) CLbufm(i)(1:nc + 1)
            END DO
            GOTO 500
         END SELECT
      END IF
      EXIT Loop_1_1
   END DO Loop_1_1
   WRITE(IDsp, 99002) " ** INVALID EDIT COMMAND"
   GOTO 300
   !   ***
   !   ***
   !   ** ERROR IN READING IN A LINE.
   !   ***
   400 WRITE(IDsp, 99002) " ** INVALID LINE"
   GOTO 300
   500 DO
      !   ***
      !   ***
      !   ** NOW WE WILL WRITE THE REST OF IMAC INTO ISCT.
      !   ***
      READ(IMac, 99002, END=600) C133
      CALL chrlnb(C133, nc)
      WRITE(ISct, 99002) C133(1:nc + 1)
   END DO
   !   ***
   !   ***
   !   ** COPY BACK FROM ISCT TO IMAC.
   !   ***

   !     * macro index is obselete - new index next time PLDMAC is called
   600 NEwind = .TRUE.

   REWIND ISct
   REWIND IMac
   DO
      READ(ISct, 99002, END=700) C133
      CALL chrlnb(C133, nc)
      WRITE(IMac, 99002) C133(1:nc + 1)
   END DO
   !   ***
   !   ***
   !   ** NOW WE CAN RETURN.
   !   ***
   700 CALL pset("PROM", cprmzz, nprmzz)
   99001 FORMAT(/" ** MACRO BUFFER OVERFLOW -- MAX LINES = ", i5/)
   99002 FORMAT(a)
   99003 FORMAT(/, a)

END SUBROUTINE pedit
