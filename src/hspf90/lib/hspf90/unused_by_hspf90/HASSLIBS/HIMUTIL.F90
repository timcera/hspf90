!     Last change:  AHA  30 Oct 102    5:14 pm
!_________________________________________________________________________________________
FUNCTION closefile(Unitnum)
   !  This subroutine closes the files that were opened by the scripts.
   !  The unit is supplied by the scripts based on the unit used in MODFLOW.
   !     fileopend boolean to test if file is opened.
   !     Unitnum   unit to close
   !     error flags should return error if file is not opened yet the script expects it to be.
   ! ************************************************************
   ! Written By: Patrick Tara
   ! Modifications List
   ! by            When     description
   !

   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32) :: closefile
   INTEGER(KIND=INT32), INTENT(IN) :: Unitnum
   !
   ! Local variable declarations
   !
   LOGICAL :: fileopened
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: CloseFile
   !      DLL_EXPORT CloseFile

   !   write(*,*)'unit to close:',unitnum
   INQUIRE(UNIT = Unitnum, OPENED=fileopened)

   IF (fileopened) CLOSE(UNIT = Unitnum)

   closefile = 0
END FUNCTION closefile


!_________________________________________________________________________________________
FUNCTION read_modflow_unformatted(Xarray, Ncol, Nrow, Layno, Infsource, Inftype, Infunit, Infname, &
      & Outftype, Outfunit, Outfname)
   ! ************************************************************
   ! Reads Unformatted Files (Head, Drawdown, or Cell-by-Cell Flow) Written by MODFLOW
   ! and stores one in xArray.
   !       xArray                  Array to be filled by this function
   !       nCol                    Number of Columns in the Array
   !       nRow                    Number of Rows in the Array
   !       layNo                   Layer Number for Array (vertical coordinate for array)
   !    infSource        Input File Source: (1=MODFLOW Head, 2=MT3D Concentration, 3=MODFLOW CBC
   ! Flow)
   !       infType            Input File Type: (0=True Binary, 1=Unformatted)
   !       infUnit            Unit Number to be Used for Opening the Input File
   !    infName            Input File name
   !       outfType        Output File Type: (-1=no output file, 0=Binary, 1=Unformatted, 2=ASCII
   ! Array, 3=ASCII R,C,L,Val)
   !       outfUnit        Unit Number to be Used for Opening the Output File (used only when
   ! outfType is not -1)
   !    outfName        Output File name (used only when outfType is not -1)
   ! ************************************************************
   ! Written By: Alaa Aly
   ! Modifications List
   ! by            When     description
   ! Patrick Tara  3/10/02  Reversed the row and columns on the array for compatibility with the vb
   ! codes
   ! Patrick Tara  3/11/02  Do not close file, File will be closed at the end of the simulation

   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Ncol
   INTEGER(KIND=INT32), INTENT(IN) :: Nrow
   INTEGER(KIND=INT32) :: read_modflow_unformatted
   REAL(KIND=REAL32), INTENT(OUT), DIMENSION(Ncol, Nrow) :: Xarray
   INTEGER(KIND=INT32), INTENT(IN) :: Layno
   INTEGER(KIND=INT32), INTENT(IN) :: Infsource
   INTEGER(KIND=INT32), INTENT(IN) :: Inftype
   INTEGER(KIND=INT32), INTENT(IN) :: Infunit
   CHARACTER(*), INTENT(IN) :: Infname
   INTEGER(KIND=INT32) :: Outftype
   INTEGER(KIND=INT32) :: Outfunit
   CHARACTER(*) :: Outfname
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: errflag, ic, ilay, ir, kper, kstp, ncolfile, nlay, nrowfile, nsper, &
         ntrans, &
         & ntstep
   LOGICAL :: fileopened
   REAL(KIND=REAL32) :: pertime, totime
   CHARACTER(16) :: text
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Read_MODFLOW_Unformatted
   !      DLL_EXPORT Read_MODFLOW_Unformatted

   read_modflow_unformatted = 0

   INQUIRE(UNIT = Infunit, OPENED=fileopened)

   IF (Inftype == 0 .AND. (.NOT.fileopened)) THEN ! input file is binary
      !  WRITE(*,*)'Opening Input Binary File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100)
   ELSE IF (Inftype == 1 .AND. (.NOT.fileopened)) THEN ! input file is unformatted
      !              WRITE(*,*)'Opening Input Unformatted File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100, ACCESS="SEQUENTIAL", &
            &FORM="UNFORMATTED")
      !             WRITE(*,*)' Input file is already opened'
   END IF

   nlay = 0 ! initialize variables
   nsper = 0
   ntstep = 0
   DO

      IF (Infsource == 1) READ(Infunit, ERR=200, END=300) kstp, kper, pertime, totime, text, &
            & ncolfile, nrowfile, ilay
      ! READ IDENTIFYING RECORD
      IF (Infsource == 2) READ(Infunit, ERR=200, END=300) ntrans, kstp, kper, totime, text, &
            & ncolfile, nrowfile, ilay

      ! check if file contains the expected information
      IF (Ncol/=ncolfile) THEN
         !    write(*,*)' Error: nCol does not match binary file. NCOL:',ncol,',NCOLFILE:',ncolfile
         errflag = -130
         ! Error: nCol is not equal to nColFile
      ELSE IF (Nrow/=nrowfile) THEN
         !    write(*,*)' Error: nRow does not match binary file. NROW:',nrow,',NROWFILE:',nrowfile
         errflag = -120
         ! Error: nRow is not equal to nRowFile
      ELSE

         IF (Infsource == 1) THEN
            ! WRITE(*,1001)TEXT,KSTP,KPER,ILAY,NCOL,NROW
            ! WRITE(*,1003)PERTIME,TOTIME
         ELSE IF (Infsource == 2) THEN
            !      WRITE(*,2001)TEXT,NTRANS,KSTP,KPER,ILAY,NCOL,NROW
            !      WRITE(*,2003)TOTIME
         END IF

         IF (Nrow <= 0) THEN
            !    write(*,*)' Error: invalid NROW. NROW:',nrow,',NROWFILE:',nrowfile
            errflag = -110
            ! Error: invalid NROW
         ELSE IF (Ncol <= 0) THEN
            !    write(*,*)' Error: invalid NCOL. NCOL:',ncol,',NCOLFILE:',ncolfile
            errflag = -109
            ! Error: invalid NCOL
         ELSE IF ((Infsource == 1 .OR. Infsource == 2) .AND. (ilay <= 0)) THEN
            errflag = -108
            ! Error: invalid ILAY
            !    write(*,*)' Error: invalid ILAY'
            GOTO 400
            !    write(*,*)' Error: invalid NLAY'
            errflag = -107
            ! Error: invalid NLAY
         ELSE

            IF (Infsource == 1 .OR. Infsource == 2) nlay = max(nlay, ilay)
            nsper = max(nsper, kper)
            ntstep = max(ntstep, kstp)

            IF ((Infsource == 1 .OR. Infsource == 2) .AND. Inftype == 0) THEN
               ! binary input file
               DO ir = 1, Nrow
                  DO ic = 1, Ncol
                     READ(Infunit, ERR=200, END=300) Xarray(ic, ir)
                     ! write(*,*) IR,IC,layNo,xArray(IC,IR)
                  END DO
               END DO
            ELSE IF ((Infsource == 1 .OR. Infsource == 2) .AND. Inftype == 1) THEN
               ! unformatted input file
               READ(Infunit, ERR=200, END=300)((Xarray(ic, ir), ic = 1, Ncol), ir = 1, Nrow)
            END IF

            IF (.NOT.((Infsource == 1 .OR. Infsource == 2) .AND. ilay == Layno)) CYCLE
            GOTO 400

            !    write(*,*)' Error: invalid layNo'
            errflag = -140
            ! Error: nLay is smaller than layNo
         END IF
      END IF
      GOTO 400
   END DO
   100 errflag = -1
   ! Error: in opening the input file
   !    write(*,*)' Error: in opening the input file'
   GOTO 400
   200 errflag = 1
   ! Error: in reading the input file
   !    write(*,*)' Error: in reading the input file'
   GOTO 400
   errflag = 2 ! NOT ENOUGH MEMORY
   !    write(*,*)' Error: NOT ENOUGH MEMORY'
   GOTO 400
   !    write(*,*)' Error/Warning: End of File Reached'
   300 errflag = 3
   ! END OF FILE

   400 CLOSE(UNIT = Infunit)

   read_modflow_unformatted = errflag
END FUNCTION read_modflow_unformatted


!_________________________________________________________________________________________
FUNCTION read_modflow_3d_unformatted(Xarray, Ncol, Nrow, Nlay, Infsource, Inftype, Infunit, &
      & Infname, Outftype, Outfunit, Outfname)
   ! ************************************************************
   ! Reads Unformatted Files (Head, Drawdown, or Cell-by-Cell Flow) Written by MODFLOW
   ! and stores one in xArray.
   !       xArray                  Array to be filled by this function
   !       nCol                    Number of Columns in the Array
   !       nRow                    Number of Rows in the Array
   !       layNo                   Layer Number for Array (vertical coordinate for array)
   !    infSource        Input File Source: (1=MODFLOW Head, 2=MT3D Concentration, 3=MODFLOW CBC
   ! Flow)
   !       infType            Input File Type: (0=True Binary, 1=Unformatted)
   !       infUnit            Unit Number to be Used for Opening the Input File
   !    infName            Input File name
   !       outfType        Output File Type: (-1=no output file, 0=Binary, 1=Unformatted, 2=ASCII
   ! Array, 3=ASCII R,C,L,Val)
   !       outfUnit        Unit Number to be Used for Opening the Output File (used only when
   ! outfType is not -1)
   !    outfName        Output File name (used only when outfType is not -1)
   ! ************************************************************
   ! Written By: Alaa Aly
   ! Modifications List
   ! by            When     description
   ! Patrick Tara  3/10/02  Reversed the row and columns on the array for compatibility with the vb
   ! codes
   ! Patrick Tara  3/11/02  Do not close file, File will be closed at the end of the simulation

   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Ncol
   INTEGER(KIND=INT32), INTENT(IN) :: Nrow
   INTEGER(KIND=INT32) :: read_modflow_3d_unformatted
   REAL(KIND=REAL32), INTENT(OUT), DIMENSION(Ncol, Nrow) :: Xarray
   INTEGER(KIND=INT32), INTENT(IN) :: Nlay
   INTEGER(KIND=INT32), INTENT(IN) :: Infsource
   INTEGER(KIND=INT32), INTENT(IN) :: Inftype
   INTEGER(KIND=INT32), INTENT(IN) :: Infunit
   CHARACTER(*), INTENT(IN) :: Infname
   INTEGER(KIND=INT32) :: Outftype
   INTEGER(KIND=INT32) :: Outfunit
   CHARACTER(*) :: Outfname
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL32) :: delt, pertim, totim
   INTEGER(KIND=INT32) :: errflag, ic, imeth, ir, kper, kstp, layno, ncolfile, nrowfile, nsper, &
         ntstep
   LOGICAL :: fileopened
   CHARACTER(16) :: text
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Read_MODFLOW_3D_Unformatted
   !      DLL_EXPORT Read_MODFLOW_3D_Unformatted

   read_modflow_3d_unformatted = 0

   INQUIRE(UNIT = Infunit, OPENED=fileopened)

   IF (Inftype == 0 .AND. (.NOT.fileopened)) THEN ! input file is binary
      !  WRITE(*,*)'Opening Input Binary File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100)
   ELSE IF (Inftype == 1 .AND. (.NOT.fileopened)) THEN ! input file is unformatted
      !              WRITE(*,*)'Opening Input Unformatted File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100, ACCESS="SEQUENTIAL", &
            &FORM="UNFORMATTED")
      !             WRITE(*,*)' Input file is already opened'
   END IF

   nsper = 0
   ntstep = 0

   IF (Infsource == 3) READ(Infunit, ERR=200, END=300) kstp, kper, text, ncolfile, nrowfile, &
         & layno

   ! Alaa - change this later layNo = (-1)*layNo

   ! check if file contains the expected information
   IF (Infsource == 3 .AND. Nlay < layno) THEN

      !    write(*,*)' Error: invalid layNo'
      errflag = -140
      ! Error: nLay is smaller than layNo
   ELSE IF (Ncol/=ncolfile) THEN
      !    write(*,*)' Error: nCol does not match binary file. NCOL:',ncol,',NCOLFILE:',ncolfile
      errflag = -130
      ! Error: nCol is not equal to nColFile
   ELSE IF (Nrow/=nrowfile) THEN
      !    write(*,*)' Error: nRow does not match binary file. NROW:',nrow,',NROWFILE:',nrowfile
      errflag = -120
      ! Error: nRow is not equal to nRowFile

   ELSE IF (Nrow <= 0) THEN
      !    write(*,*)' Error: invalid NROW. NROW:',nrow,',NROWFILE:',nrowfile
      errflag = -110
      ! Error: invalid NROW
   ELSE IF (Ncol <= 0) THEN
      errflag = -109
      ! Error: invalid NCOL
      !    write(*,*)' Error: invalid NCOL. NCOL:',ncol,',NCOLFILE:',ncolfile
      GOTO 400
      !    write(*,*)' Error: invalid ILAY'
      errflag = -108
      ! Error: invalid ILAY
   ELSE IF (Infsource == 3 .AND. Nlay <= 0) THEN
      !    write(*,*)' Error: invalid NLAY'
      errflag = -107
      ! Error: invalid NLAY
   ELSE

      IF (Infsource == 3) READ(Infunit, ERR=200, END=300) imeth, delt, pertim, totim

      IF (Infsource == 3 .AND. Inftype == 0) THEN
         ! binary 3D file
         DO ir = 1, Nrow
            DO ic = 1, Ncol
               READ(Infunit, ERR=200, END=300) Xarray(ic, ir)
            END DO
         END DO
      ELSE IF (Infsource == 3 .AND. Inftype == 1) THEN
         ! unformatted 3D input file
         READ(Infunit, ERR=200, END=300)((Xarray(ic, ir), ic = 1, Ncol), ir = 1, Nrow)

         ! cancel the following two statements to read one array only as specified by COMPACT BUDGET
         ! FILES
         !      IF((infSource .eq. 1 .OR. infSource .eq. 2) .AND. iLay .eq. layNo) GOTO 1933
         !      goto 1700
      END IF
   END IF
   GOTO 400
   100 errflag = -1
   ! Error: in opening the input file
   !    write(*,*)' Error: in opening the input file'
   GOTO 400
   200 errflag = 1
   ! Error: in reading the input file
   !    write(*,*)' Error: in reading the input file'
   GOTO 400
   errflag = 2 ! NOT ENOUGH MEMORY
   !    write(*,*)' Error: NOT ENOUGH MEMORY'
   GOTO 400
   !    write(*,*)' Error/Warning: End of File Reached'
   300 errflag = 3
   ! END OF FILE

   400 CLOSE(UNIT = Infunit)

   read_modflow_3d_unformatted = errflag
END FUNCTION read_modflow_3d_unformatted


!_________________________________________________________________________________________

FUNCTION read_modflow_list(Xarray, Layarray, Colarray, Rowarray, Ncol, Nrow, Ncells, Inftype, &
      & Infunit, Infname, Outftype, Outfunit, Outfname)
   ! ************************************************************
   ! Reads List Unformatted Files Written by MODFLOW-96 (subroutine UBDSVA)
   ! and stores it in xArray and stores location in layArray, rowArray, and colArray.
   !       xArray                  Array to be filled by this function
   !       nCol                    Number of Columns in the Array
   !       nRow                    Number of Rows in the Array
   !    infSource        Input File Source. Used only for Identification Purposes (1=MODFLOW River,
   ! 2=MODFLOW Drain, 3=MODFLOW Stream, 4=MODFLOW GHB, 5=MOFLOW Well)
   !       infType            Input File Type: (0=True Binary, 1=Unformatted)
   !       infUnit            Unit Number to be Used for Opening the Input File
   !    infName            Input File name
   !       outfType        Output File Type: (-1=no output file, 0=Binary, 1=Unformatted, 2=ASCII)
   !       outfUnit        Unit Number to be Used for Opening the Output File (used only when
   ! outfType is not -1)
   !    outfName        Output File name (used only when outfType is not -1)
   ! ************************************************************
   ! Written By: Alaa Aly
   ! Modifications List
   ! by            When     description
   ! Alaa Aly     11-29-01
   ! Patrick Tara  3/11/02  Do not close file, File will be closed at the end of the simulation
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Ncells
   INTEGER(KIND=INT32) :: read_modflow_list
   REAL(KIND=REAL32), INTENT(OUT), DIMENSION(Ncells) :: Xarray
   REAL(KIND=REAL32), INTENT(INOUT), DIMENSION(Ncells) :: Layarray
   REAL(KIND=REAL32), INTENT(OUT), DIMENSION(Ncells) :: Colarray
   REAL(KIND=REAL32), INTENT(INOUT), DIMENSION(Ncells) :: Rowarray
   INTEGER(KIND=INT32), INTENT(IN) :: Ncol
   INTEGER(KIND=INT32), INTENT(IN) :: Nrow
   INTEGER(KIND=INT32), INTENT(IN) :: Inftype
   INTEGER(KIND=INT32), INTENT(IN) :: Infunit
   CHARACTER(*), INTENT(IN) :: Infname
   INTEGER(KIND=INT32), INTENT(IN) :: Outftype
   INTEGER(KIND=INT32), INTENT(IN) :: Outfunit
   CHARACTER(*), INTENT(IN) :: Outfname
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL32) :: delt, pertim, pertime, q, totim, totime
   INTEGER(KIND=INT32) :: errflag, fileflag, ic, icell, icrl, ierr, il, ilay, infsource, ir, kper, &
         & kstp, ncellsfile, ncolfile, nlay, nrowfile, nsper, ntrans, ntstep
   LOGICAL :: fileopened
   CHARACTER(16) :: text
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Read_MODFLOW_List
   !      DLL_EXPORT Read_MODFLOW_List

   read_modflow_list = 0

   99001 FORMAT(" READING ", A16, " T.STEP ", I3, " S.PERIOD ", I3, " Nlay ", I2, " Ncol=", I4, &
         &" Nrow=", I4)
   99002 FORMAT(" LENGTH OF STRESS PERIOD = ", F10.2, "  TOTAL TIME ELAPSED = ", F10.2)
   99003 FORMAT(" Reading Array...... ")
   99004 FORMAT(" Finished Reading Array. ")

   99005 FORMAT(" READING ", A16, "TransStep ", I3, " T.STEP ", I3, " S.PERIOD ", I3, " LAYER ", I2&
         , &
         &" Ncol=", I4, " Nrow=", I4)
   99006 FORMAT("  TOTAL TIME ELAPSED = ", F10.2)

   INQUIRE(UNIT = Infunit, OPENED=fileopened)

   IF (Inftype == 0 .AND. (.NOT.fileopened)) THEN ! input file is binary
      !       WRITE(*,*)'Opening Input Binary File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100)
   ELSE IF (Inftype == 1 .AND. (.NOT.fileopened)) THEN ! input file is unformatted
      !          WRITE(*,*)'Opening Input Unformatted File: ',INFNAME
      OPEN(UNIT = Infunit, FILE=Infname, STATUS="OLD", ERR=100, ACCESS="SEQUENTIAL", &
            &FORM="UNFORMATTED")
      !         WRITE(*,*)' Input file is already opened'
   END IF

   IF (Outftype == 0) THEN ! output file is binary
      !        WRITE(*,*)'Opening Output Binary File: ',OUTFNAME
      OPEN(UNIT = Outfunit, FILE=Outfname, STATUS="REPLACE", ACTION="WRITE")
   ELSE IF (Outftype == 1) THEN ! output file is unformatted
      !        WRITE(*,*)'Opening Output Unformatted File: ',OUTFNAME
      OPEN(UNIT = Outfunit, FILE=Outfname, STATUS="REPLACE", ACCESS="SEQUENTIAL", &
            &FORM="UNFORMATTED", ACTION="WRITE")
   ELSE IF (Outftype == 2 .OR. Outftype == 3) THEN ! OUTFYPE = 2 ==> output file is ASCII
      !        WRITE(*,*)'Opening Output ASCII File: ',OUTFNAME
      OPEN(UNIT = Outfunit, FILE=Outfname, STATUS="REPLACE", ACCESS="SEQUENTIAL", FORM= &
            "FORMATTED", &
            & ACTION="WRITE")
   END IF

   ! initialize variables
   nsper = 0
   ntstep = 0
   DO

      ! READ IDENTIFYING RECORD
      READ(Infunit, ERR=200, END=300) kstp, kper, text, ncolfile, nrowfile, nlay
      READ(Infunit, ERR=200, END=300) fileflag, delt, pertim, totim
      READ(Infunit, ERR=200, END=300) ncellsfile

      nlay = -nlay
      ! check if file contains the expected information
      IF (Ncells/=ncellsfile) THEN

         errflag = -140
         ! Error: nCells is not equal to nCellsFile
         !    write(*,*)' Error: invalid layNo'
         GOTO 300
      ELSE IF (Ncol/=ncolfile) THEN
         errflag = -130
         ! Error: nCol is not equal to nColFile
         !    write(*,*)' Error: invalid nCol'
         GOTO 300
      ELSE IF (Nrow/=nrowfile) THEN
         errflag = -120
         ! Error: nRow is not equal to nRowFile
         !    write(*,*)' Error: invalid nRow'
         GOTO 300
      ELSE IF (Nrow <= 0) THEN
         errflag = -110
         ! Error: invalid NROW
         !    write(*,*)' Error: invalid NROW'
         GOTO 300
      ELSE IF (Ncol <= 0) THEN
         errflag = -109
         ! Error: invalid NCOL
         !    write(*,*)' Error: invalid NCOL'
         GOTO 300
         errflag = -108
         ! Error: invalid ILAY
         !    write(*,*)' Error: invalid ILAY'
         GOTO 300
      ELSE IF (nlay <= 0) THEN
         errflag = -107
         ! Error: invalid NLAY
         !    write(*,*)' Error: invalid NLAY'
         GOTO 300
      ELSE

         nsper = max(nsper, kper)
         ntstep = max(ntstep, kstp)

         ! write output file, only if outfType is not -1
         IF (Outftype == 0 .OR. Outftype == 1) THEN
            ! output file is binary or unformatted
            WRITE(Outfunit) kstp, kper, text, ncolfile, nrowfile, nlay
            WRITE(Outfunit) fileflag, delt, pertim, totim
            WRITE(Outfunit) ncellsfile
         ELSE IF (Outftype == 2) THEN
            ! ASCII
            WRITE(Outfunit, 99007) kstp, kper, text, ncolfile, nrowfile, nlay

            99007 FORMAT(2I5, A16, 3I5)
            WRITE(Outfunit, 99008) fileflag, delt, pertim, totim
            99008 FORMAT(I5, 3G30.6)
            WRITE(Outfunit, 99009) ncellsfile
            99009 FORMAT(I5)
         END IF

         !   WRITE(*,*) ! write blank line
         !   WRITE(*,1002)TEXT,KSTP,KPER,NLAY,NCOL,NROW
         !   WRITE(*,1003)PERTIME,TOTIME

         IF (infsource == 1 .OR. infsource == 2) nlay = max(nlay, ilay)
         nsper = max(nsper, kper)
         ntstep = max(ntstep, kstp)

         ! Finally, Ready To Do The Real Work: Read Cell-By-Cell Flows
         DO icell = 1, Ncells
            READ(Infunit, ERR=200) icrl, q
            Layarray(icell) = int(icrl / (Ncol * Nrow)) + 1
            icrl = icrl - (Layarray(icell) - 1) * Ncol * Nrow
            Rowarray(icell) = int(icrl / Ncol) + 1
            Colarray(icell) = icrl - (Rowarray(icell) - 1) * Ncol
            Xarray(icell) = q
            ! write output file, only if outfType is not -1
            IF (Outftype == 0 .OR. Outftype == 1) THEN
               ! output file is binary or unformatted
               WRITE(Outfunit, ERR=200) icrl, q
            ELSE IF (Outftype == 2) THEN
               ! ASCII
               WRITE(Outfunit, 99010, ERR=200) icrl, q
               99010 FORMAT(I20, G30.8)
            END IF

         END DO
      END IF
   END DO
   100 errflag = -1
   ! Error: in opening the input file
   !    write(*,*)' Error: in opening the input file'
   GOTO 300
   200 errflag = 1
   ! Error: in reading the input file
   !    write(*,*)' Error: in reading the input file'
   GOTO 300
   errflag = 2 ! NOT ENOUGH MEMORY
   !    write(*,*)' Error: NOT ENOUGH MEMORY'

   300 CLOSE(UNIT = Infunit)
   !      IF(outfType .ge. 0) CLOSE(UNIT=OUTFUNIT)

   read_modflow_list = errflag
END FUNCTION read_modflow_list


!_________________________________________________________________________________________

!_________________________________________________________________________________________
FUNCTION read_integer_array(Ia, Aname, Ii, Jj, K, Infunit, Infname)
   ! ************************************************************
   ! THIS SUBROUTINE IS USED TO INPUT 1 OR 2D INTEGER ARRAYS
   ! BY BLOCK, ZONAL, LIST-DIRECTED, UNFORMATTED,
   ! OR ANY USER-SPECIFIED FORMAT.
   ! IA         Integer Array to be Read from File.
   ! ANAME         Array Name. Only Used for Identification Purposes.
   ! II            Number of Rows in Array.
   ! JJ            Number of Columns in Array.
   ! K             Layer Number. Only Used for Identification Purposes.
   ! infUnit       Input File Unit Number.
   ! infName       Input File Name.
   ! ********************************************************
   ! Modified from U2DINT in MCDONALD AND HARBAUGH (1988) as Modified in Zheng (1992).
   ! Written By: Alaa Aly
   ! last modified: 11-29-01

   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ii
   INTEGER, INTENT(IN) :: Jj
   INTEGER :: read_integer_array
   INTEGER, INTENT(INOUT), DIMENSION(Jj, Ii) :: Ia
   CHARACTER(24) :: Aname
   INTEGER :: K
   INTEGER, INTENT(INOUT) :: Infunit
   CHARACTER(50), INTENT(IN) :: Infname
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: fmtin
   INTEGER :: i, i1, i2, iconst, ierr, iprn, iread, iz, j, j1, j2, n, nblock, nn, nzones
   INTEGER, ALLOCATABLE, DIMENSION(:) :: izv
   LOGICAL :: opd
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Read_Integer_Array
   !      DLL_EXPORT Read_Integer_Array

   read_integer_array = 0

   ! Check if input file is open
   IF (Infunit == 0) THEN
      read_integer_array = -11
      RETURN
   ELSE
      INQUIRE(UNIT = iabs(Infunit), OPENED=opd)
      IF (.NOT.opd) THEN
         IF (Infunit > 0) OPEN(UNIT = iabs(Infunit), FILE=Infname, STATUS="OLD", ERR=100, &
               &ACCESS="SEQUENTIAL", FORM="FORMATTED", ACTION="READ")
         IF (Infunit < 0) OPEN(UNIT = iabs(Infunit), FILE=Infname, STATUS="OLD", ERR=100, &
               &ACTION="READ")
      END IF
      ! Make infUnit ready for usage
      Infunit = iabs(Infunit)
      !
      !--READ ARRAY CONTROL RECORD
      !  =========================
      READ(Infunit, 99001) iread, iconst, fmtin, iprn
      99001 FORMAT(I10, I10, A20, I10)

      !
      !--IF IREAD=0, SET ALL ARRAY VALUES EQUAL TO ICONST.
      !  =================================================
      IF (iread/=0) THEN
         !
         !--IF IREAD=100, INPUT ARRAY USING FORMAT FMTIN
         !  ============================================
         IF (iread == 100) THEN
            !
            DO i = 1, Ii
               READ(Infunit, fmtin)(Ia(j, i), j = 1, Jj)
            END DO
            !
            !--IF IREAD=101, INPUT ARRAY USING BLOCK FORMAT
            !  ============================================
         ELSE IF (iread == 101) THEN
            !
            !
            !--READ NUMBER OF BLOCKS
            READ(Infunit, *) nblock
            !
            !--READ VALUE OF EACH BLOCK
            !--AND ASSIGN VALUE TO CELLS WITHIN THE BLOCK
            DO n = 1, nblock
               READ(Infunit, *) i1, i2, j1, j2, iz
               DO i = i1, i2
                  DO j = j1, j2
                     Ia(j, i) = iz
                  END DO
               END DO
            END DO
            !
            !--IF IREAD=102, INPUT ARRAY USING ZONAL FORMAT
            !  ============================================
         ELSE IF (iread == 102) THEN
            !
            !--READ NUMBER OF ZONES
            READ(Infunit, *) nzones
            ! alaa - canceled this in favor of dynamic memory allocation
            !      IF(NZONES.GT.NZMAX) THEN
            !      STOP
            !      ENDIF
            ALLOCATE(izv(nzones), stat=ierr)
            IF (ierr/=0) THEN
               ! if memory is not allocated: report an error and quit
               read_integer_array = -1
               RETURN
            ELSE
               ! alaa - end of change

               !
               !--READ ZONAL MAP WITH FORMAT FMTIN
               READ(Infunit, *)(izv(n), n = 1, nzones)
               DO i = 1, Ii
                  READ(Infunit, fmtin)(Ia(j, i), j = 1, Jj)
               END DO
               !
               !--ASSIGN ZONAL VALUES
               DO i = 1, Ii
                  DO j = 1, Jj
                     nn = Ia(j, i)
                     IF (nn == 0) THEN
                        Ia(j, i) = 0
                     ELSE
                        Ia(j, i) = izv(nn)
                     END IF
                  END DO
               END DO
               DEALLOCATE(izv)
            END IF
            !
            !--IF IREAD=103, INPUT ARRAY USING FREE FORMAT
            !  ===========================================
         ELSE IF (iread/=103) THEN
            !
            !--IF IREAD IS EQUAL TO ANY OTHER VALUES,
            !--READ ARRAY VALUES FROM AN EXTERNAL FILE ON UNIT [IREAD]
            !  =======================================================
            !
            !--CHECK IF THE EXTERNAL FILE HAS BEEN OPENED.  IF NOT, OPEN
            INQUIRE(UNIT = iabs(iread), OPENED=opd)
            IF (.NOT.opd) THEN
               IF (iread > 0) THEN
                  OPEN(UNIT = iabs(iread), FILE=Infname, STATUS="OLD", ERR=100, &
                        & ACCESS="SEQUENTIAL", FORM="FORMATTED", ACTION="READ")
                  DO i = 1, Ii
                     READ(iread, fmtin)(Ia(j, i), j = 1, Jj)
                  END DO
               END IF
               IF (iread < 0) THEN
                  OPEN(UNIT = iabs(iread), FILE=Infname, STATUS="OLD", ERR=100, ACTION="READ")
                  READ(iabs(iread))
                  READ(iabs(iread)) Ia
               END IF
            END IF
            CLOSE(iabs(iread))
         ELSE
            !
            !--READ ARRAY VALUES WITH FREE FORMAT
            READ(Infunit, *)((Ia(j, i), j = 1, Jj), i = 1, Ii)
         END IF

         !
         !--IF ICONST NOT ZERO THEN MULTIPLY ARRAY VALUES BY ICONST.
         IF (iconst/=0) THEN
            DO i = 1, Ii
               DO j = 1, Jj
                  Ia(j, i) = Ia(j, i) * iconst
               END DO

            END DO
         END IF
         read_integer_array = 1
      ELSE
         !
         DO i = 1, Ii
            DO j = 1, Jj
               Ia(j, i) = iconst
            END DO

         END DO
      END IF
      RETURN
   END IF
   100 read_integer_array = -10
   RETURN
END FUNCTION read_integer_array


!
!____________________________________________________________________________________
FUNCTION read_real_array(A, Aname, Ii, Jj, K, Infunit, Infname)
   ! ********************************************************
   ! THIS SUBROUTINE IS USED TO INPUT 1 OR 2D REAL ARRAYS,
   ! BY BLOCK, ZONAL, LIST-DIRECTED, UNFORMATTED,
   ! OR ANY USER-SPECIFIED FORMAT.
   ! A         Real Array to be Read from File.
   ! ANAME         Array Name. Only Used for Identification Purposes.
   ! II            Number of Rows in Array.
   ! JJ            Number of Columns in Array.
   ! K             Layer Number. Only Used for Identification Purposes.
   ! infUnit       Input File Unit Number.
   ! infName       Input File Name.
   ! ********************************************************
   ! Modified from U2DREL in MCDONALD AND HARBAUGH (1988) as Modified in Zheng (1992).
   ! Written By: Alaa Aly
   ! last modified: 11-29-01
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ii
   INTEGER, INTENT(IN) :: Jj
   INTEGER :: read_real_array
   REAL, INTENT(INOUT), DIMENSION(Jj, Ii) :: A
   CHARACTER(24) :: Aname
   INTEGER :: K
   INTEGER, INTENT(IN) :: Infunit
   CHARACTER(50), INTENT(IN) :: Infname
   !
   ! Local variable declarations
   !
   REAL :: const, zz
   CHARACTER(20) :: fmtin
   INTEGER :: i, i1, i2, ierr, iprn, iread, j, j1, j2, n, nblock, nn, nzones
   LOGICAL :: opd
   REAL, ALLOCATABLE, DIMENSION(:) :: zv
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Read_Real_Array
   !      DLL_EXPORT Read_Real_Array

   read_real_array = 0

   ! Check if input file is open
   IF (Infunit == 0) THEN
      read_real_array = -11
      RETURN
   ELSE
      INQUIRE(UNIT = iabs(Infunit), OPENED=opd)
      IF (.NOT.opd) THEN
         IF (Infunit > 0) OPEN(UNIT = iabs(Infunit), FILE=Infname, STATUS="OLD", ERR=100, &
               &ACCESS="SEQUENTIAL", FORM="FORMATTED", ACTION="READ")
         IF (Infunit < 0) OPEN(UNIT = iabs(Infunit), FILE=Infname, STATUS="OLD", ERR=100, &
               &ACTION="READ")
      END IF
      !
      !--READ ARRAY CONTROL RECORD
      !  =========================
      READ(Infunit, 99001) iread, const, fmtin, iprn
      99001 FORMAT(I10, F10.0, A20, I10)
      !
      !--IF IREAD=0, SET ALL ARRAY VALUES EQUAL TO CONST.
      !  ================================================
      IF (iread/=0) THEN
         !
         !--IF IREAD=100, INPUT ARRAY USING FORMAT FMTIN
         !  ============================================
         IF (iread == 100) THEN
            !
            DO i = 1, Ii
               READ(Infunit, fmtin)(A(j, i), j = 1, Jj)
            END DO
            !
            !--IF IREAD=101, INPUT ARRAY USING BLOCK FORMAT
            !  ============================================
         ELSE IF (iread == 101) THEN
            !
            !--READ NUMBER OF BLOCKS
            READ(Infunit, *) nblock
            !
            !--READ VALUE OF EACH BLOCK
            !--AND ASSIGN VALUE TO CELLS WITHIN THE BLOCK
            DO n = 1, nblock
               READ(Infunit, *) i1, i2, j1, j2, zz
               DO i = i1, i2
                  DO j = j1, j2
                     A(j, i) = zz
                  END DO
               END DO
            END DO
            !
            !--IF IREAD=102, INPUT ARRAY USING ZONAL FORMAT
            !  ============================================
         ELSE IF (iread == 102) THEN
            !
            !--READ NUMBER OF ZONES
            READ(Infunit, *) nzones
            ! alaa - canceled this in favor of dynamic memory allocation
            !      IF(NZONES.GT.NZMAX) THEN
            !      STOP
            !      ENDIF
            ALLOCATE(zv(nzones), stat=ierr)
            IF (ierr/=0) THEN
               ! if memory is not allocated: report an error and quit
               read_real_array = -1
               RETURN
            ELSE
               ! alaa - end of change

               !--READ ZONAL MAP WITH FORMAT FMTIN
               READ(Infunit, *)(zv(n), n = 1, nzones)
               DO i = 1, Ii
                  READ(Infunit, fmtin)(A(j, i), j = 1, Jj)
               END DO
               !
               !--ASSIGN ZONAL VALUES
               DO i = 1, Ii
                  DO j = 1, Jj
                     nn = A(j, i)
                     IF (nn == 0) THEN
                        A(j, i) = 0
                     ELSE
                        A(j, i) = zv(nn)
                     END IF
                  END DO
               END DO

               DEALLOCATE(zv)
            END IF
            !
            !--IF IREAD=103, INPUT ARRAY USING FREE FORMAT
            !  ===========================================
         ELSE IF (iread/=103) THEN
            !
            !--IF IREAD IS EQUAL TO ANY OTHER VALUES,
            !--READ ARRAY VALUES FROM AN EXTERNAL FILE ON UNIT [IREAD]
            !  =======================================================
            !
            INQUIRE(UNIT = iabs(iread), OPENED=opd)
            IF (.NOT.opd) THEN
               IF (iread > 0) THEN
                  OPEN(UNIT = iabs(iread), FILE=Infname, STATUS="OLD", ERR=100, &
                        & ACCESS="SEQUENTIAL", FORM="FORMATTED", ACTION="READ")
                  DO i = 1, Ii
                     READ(iread, fmtin)(A(j, i), j = 1, Jj)
                  END DO
               END IF
               IF (iread < 0) THEN
                  OPEN(UNIT = iabs(iread), FILE=Infname, STATUS="OLD", ERR=100, ACTION="READ")
                  READ(iabs(iread))
                  READ(iabs(iread)) A
               END IF
            END IF
            CLOSE(iabs(iread))
         ELSE
            !
            !--READ ARRAY VALUES WITH FREE FORMAT
            READ(Infunit, *)((A(j, i), j = 1, Jj), i = 1, Ii)
         END IF

         !--IF CONST NOT ZERO THEN MULTIPLY ARRAY VALUES BY CONST.
         IF (const/=0) THEN
            DO i = 1, Ii
               DO j = 1, Jj
                  A(j, i) = A(j, i) * const
               END DO

            END DO
         END IF
         read_real_array = 1
      ELSE
         !
         DO i = 1, Ii
            DO j = 1, Jj
               A(j, i) = const
            END DO
         END DO
      END IF
      RETURN
   END IF
   100 read_real_array = -10
   RETURN
END FUNCTION read_real_array


!_________________________________________________________________________________
FUNCTION write_integer_array(Iarray, Text, Ncol, Nrow, Ilay, Outfunit, Outftype, Outfname, Ihead, &
      & Headerunit)
   ! ************************************************************
   ! Writes A Real 1 or 2D Integer Array To a File.
   ! [MODIFIED FROM MCDONALD AND HARBAUGH (1988)].
   ! rArray        Integer 2-D Array to be written to the output file.
   ! TEXT          Identifying Text. Used only to Enhance Output Documentation.
   ! NCOL          Number of Columns in rArray
   ! NROW          Number of Rows in rArray
   ! ILAY          Layer Number for rArray. Used only to Enhance Output Documentation.
   ! outfUnit      Output File Unit Number.
   ! outfType      Flag to Determine whether Output File is Replaced (outfType = 0) or Appended to
   ! (outfType = 1)
   ! outfName      Output File Name
   ! IHEAD         Flag to Determine whether a MODFLOW-type header is Written before the Array
   ! (IHEAD
   ! = 1) or not (IHEAD = 0)
   ! headerUnit    Unit Number to Appear in Array Header
   ! ************************************************************
   ! Written By: Alaa Aly
   ! last modified: 11-29-01
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncol
   INTEGER, INTENT(IN) :: Nrow
   INTEGER :: write_integer_array
   INTEGER, INTENT(IN), DIMENSION(Ncol, Nrow) :: Iarray
   CHARACTER(24), INTENT(IN) :: Text
   INTEGER, INTENT(IN) :: Ilay
   INTEGER, INTENT(INOUT) :: Outfunit
   INTEGER, INTENT(IN) :: Outftype
   CHARACTER(50), INTENT(IN) :: Outfname
   INTEGER, INTENT(IN) :: Ihead
   INTEGER, INTENT(INOUT) :: Headerunit
   !
   ! Local variable declarations
   !
   INTEGER :: const, i, iprn, j
   CHARACTER(20) :: fmtout
   LOGICAL :: opd
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Write_Integer_Array
   !      DLL_EXPORT Write_Integer_Array

   write_integer_array = 0

   ! Check if output file is open
   IF (Outfunit == 0) THEN
      write_integer_array = -11
      RETURN
   ELSE
      INQUIRE(UNIT = iabs(Outfunit), OPENED=opd)
      IF (.NOT.opd) THEN
         IF (Outfunit > 0 .AND. Outftype == 0) THEN
            OPEN(UNIT = Outfunit, FILE=Outfname, ERR=100, ACCESS="SEQUENTIAL", FORM="FORMATTED", &
                  & ACTION="WRITE")
         ELSE IF (Outfunit > 0 .AND. Outftype == 1) THEN
            OPEN(UNIT = Outfunit, FILE=Outfname, STATUS="REPLACE", ERR=100, ACCESS="SEQUENTIAL", &
                  & FORM="FORMATTED", ACTION="WRITE")
         ELSE IF (Outfunit < 0 .AND. Outftype == 0) THEN
            OPEN(UNIT=-Outfunit, FILE=Outfname, ERR=100, ACTION="WRITE")
         ELSE IF (Outfunit < 0 .AND. Outftype == 1) THEN
            OPEN(UNIT=-Outfunit, FILE=Outfname, STATUS="REPLACE", ERR=100, ACTION="WRITE")
         END IF
      END IF

      ! Prepare Output File Unit Number for Usage
      IF (Headerunit > 0 .AND. Outfunit < 0) Headerunit = -Headerunit
      Outfunit = iabs(Outfunit)

      const = 1
      iprn = -1
      fmtout(1:1) = "("

      !--Write the header
      IF (Ihead == 1) WRITE(Outfunit, 99001) Headerunit, const, "(", Ncol, "I5)", iprn, Text, &
            & Ilay
      99001 FORMAT(I10, I10, A1, I6, A3, I12, 5X, A24, " - IN LAYER", I3)

      !--Write array values
      DO i = 1, Nrow
         WRITE(Outfunit, "(10000I5)")(Iarray(j, i), j = 1, Ncol)
      END DO

      CLOSE(Outfunit)
      write_integer_array = 1
      RETURN
   END IF
   100 write_integer_array = -10
   RETURN
   write_integer_array = -1
   RETURN
END FUNCTION write_integer_array


!
!________________________________________________________________________________________
FUNCTION write_real_array(Rarray, Text, Ncol, Nrow, Ilay, Outfunit, Outftype, Outfname, Ihead, &
      & Headerunit)
   ! ****************************************************************
   ! Writes A Real 1 or 2D Real Array To a File.
   ! [MODIFIED FROM MCDONALD AND HARBAUGH (1988)].
   ! rArray        Real 2-D Array to be written to the output file.
   ! TEXT          Identifying Text. Used only to Enhance Output Documentation.
   ! NCOL          Number of Columns in rArray
   ! NROW          Number of Rows in rArray
   ! ILAY          Layer Number for rArray. Used only to Enhance Output Documentation.
   ! outfUnit      Output File Unit Number.
   ! outfType      Flag to Determine whether Output File is Replaced (outfType = 0) or Appended to
   ! (outfType = 1)
   ! outfName      Output File Name
   ! IHEAD         Flag to Determine whether a MODFLOW-type header is Written before the Array
   ! (IHEAD
   ! = 1) or not (IHEAD = 0)
   ! headerUnit    Unit Number to Appear in Array Header
   ! ****************************************************************
   ! Written By: Alaa Aly
   ! last modified: 11-29-01
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncol
   INTEGER, INTENT(IN) :: Nrow
   INTEGER :: write_real_array
   REAL, INTENT(IN), DIMENSION(Ncol, Nrow) :: Rarray
   CHARACTER(24), INTENT(IN) :: Text
   INTEGER, INTENT(IN) :: Ilay
   INTEGER, INTENT(INOUT) :: Outfunit
   INTEGER, INTENT(IN) :: Outftype
   CHARACTER(50), INTENT(IN) :: Outfname
   INTEGER, INTENT(IN) :: Ihead
   INTEGER, INTENT(INOUT) :: Headerunit
   !
   ! Local variable declarations
   !
   REAL :: const
   INTEGER :: i, iprn, j
   LOGICAL :: opd
   !
   ! End of declarations
   !

   !GCC$ ATTRIBUTES DLLEXPORT :: Write_Real_Array
   !      DLL_EXPORT Write_Real_Array

   write_real_array = 0

   ! Check if output file is open
   IF (Outfunit == 0) THEN
      write_real_array = -11
      RETURN
   ELSE
      INQUIRE(UNIT = iabs(Outfunit), OPENED=opd)
      IF (.NOT.opd) THEN
         IF (Outfunit > 0 .AND. Outftype == 0) THEN
            OPEN(UNIT = Outfunit, FILE=Outfname, ERR=100, ACCESS="SEQUENTIAL", FORM="FORMATTED", &
                  & ACTION="WRITE")
         ELSE IF (Outfunit > 0 .AND. Outftype == 1) THEN
            OPEN(UNIT = Outfunit, FILE=Outfname, STATUS="REPLACE", ERR=100, ACCESS="SEQUENTIAL", &
                  & FORM="FORMATTED", ACTION="WRITE")
         ELSE IF (Outfunit < 0 .AND. Outftype == 0) THEN
            OPEN(UNIT=-Outfunit, FILE=Outfname, ERR=100, ACTION="WRITE")
         ELSE IF (Outfunit < 0 .AND. Outftype == 1) THEN
            OPEN(UNIT=-Outfunit, FILE=Outfname, STATUS="REPLACE", ERR=100, ACTION="WRITE")
         END IF
      END IF

      ! Prepare Output File Unit Number for Usage
      IF (Headerunit > 0 .AND. Outfunit < 0) Headerunit = -Headerunit
      Outfunit = iabs(Outfunit)

      const = 1.0
      iprn = -1

      !--Write the header
      IF (Ihead == 1) WRITE(Outfunit, 99001) Headerunit, const, "(", Ncol, "I5)", iprn, Text, &
            & Ilay
      99001 FORMAT(I10, F10.3, A1, I6, A3, I12, 5X, A24, " - IN LAYER", I3)

      !--Write array values
      DO i = 1, Nrow
         WRITE(Outfunit, "(10000G30.7)")(Rarray(j, i), j = 1, Ncol)
      END DO

      CLOSE(Outfunit)
      write_real_array = 1
      RETURN
   END IF
   100 write_real_array = -10
   RETURN
   write_real_array = -1
   RETURN
END FUNCTION write_real_array


FUNCTION write_binout(Binname, Nval, Values, Namelen, Namestring, Opname, Opid, Section, Unitflag, &
      & Printlevel, Curdate, Firstloop, Openflag)
   ! ****************************************************************
   ! Writes a real array of values as a record of an HSPF Binary Output file
   ! Binname      Name of binary output file
   ! Nval          Number of values
   ! Values        Real 1-D Array to be written to the output file.
   ! NameLen       Lengths of variable names (Max length of ten each)
   ! NameString    String of variable names, starting at positions 1, 11, 21,...
   ! Opname        Operation type name (PERLND, IMPLND, RCHRES, etc)
   ! OpID          Operation ID number
   ! Section       Section name (PWATER, etc)
   ! UnitFlag      1=English, 2=Metric - simply passed on to file
   ! PrintLevel    3=Daily, 4=Monthly, 5=Annually (2=Interval not implemented?)
   ! CurDate       Year, Month, Day, Hour, Minute, Second (Seconds not written to file)
   ! FirstLoop     1 if first time through, so must write headers, else 0
   ! OpenFlag      1 if first segment in loop, so open file; 2 if last so close, else 0
   !
   ! ****************************************************************
   ! Written By: Tom Jobes, AQUA TERRA Consultants
   ! last modified: 27-Sep-2002
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: write_binout
   CHARACTER(*), INTENT(IN) :: Binname
   REAL, INTENT(IN), DIMENSION(Nval) :: Values
   INTEGER, INTENT(IN), DIMENSION(Nval) :: Namelen
   CHARACTER(*), INTENT(IN) :: Namestring
   CHARACTER(*), INTENT(IN) :: Opname
   INTEGER, INTENT(IN) :: Opid
   CHARACTER(*), INTENT(IN) :: Section
   INTEGER, INTENT(IN) :: Unitflag
   INTEGER, INTENT(IN) :: Printlevel
   INTEGER, INTENT(IN), DIMENSION(6) :: Curdate
   INTEGER, INTENT(IN) :: Firstloop
   INTEGER, INTENT(IN) :: Openflag
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: binu, i0, i1
   INTEGER :: errflg, i, ios
   CHARACTER(8) :: lopname, lsection
   !
   ! End of declarations
   !

   DATA i0, i1, binu/0, 1, 151/

   !GCC$ ATTRIBUTES DLLEXPORT :: Write_Binout
   !      DLL_EXPORT Write_Binout

   errflg = 0

   WRITE(lopname, 99001)(Opname(i:i), i = 1, 6)
   WRITE(lsection, 99001)(Section(i:i), i = 1, 6)

   IF (Openflag == 1) THEN
      IF (Firstloop == 1) THEN
         !open new file to write
         OPEN(binu, FILE=Binname, ACCESS="SEQUENTIAL", FORM="UNFORMATTED", STATUS="UNKNOWN", &
               & IOSTAT=ios, ERR=100)
      ELSE
         !open the file this interval for append
         i = 0
         20 OPEN(binu, FILE=Binname, ACCESS="SEQUENTIAL", FORM="UNFORMATTED", STATUS="OLD", &
               & POSITION="APPEND", IOSTAT=ios, ERR=40)
         40 i = i + 1
         IF (ios/=0 .AND. i < 1000) GOTO 20
         IF (ios/=0) GOTO 100
      END IF
   END IF

   !at start of run, write the header
   IF (Firstloop == 1) WRITE(binu) i0, lopname, Opid, lsection, &
         & (Namelen(i), Namestring(10 * (i - 1) + 1:10 * (i - 1) + Namelen(i)), i = 1, &
         & Nval)

   !always write data
   WRITE(binu) i1, lopname, Opid, lsection, Unitflag, Printlevel, (Curdate(i), i = 1, 5), &
         & (Values(i), i = 1, Nval)

   !last time through this interval
   IF (Openflag == 2) CLOSE(binu)

   write_binout = errflg
   RETURN

   100 errflg = ios - 16384
   write_binout = errflg
   !write (*,*) 'WriteBinout:',Opname,':',lOpname,':',Section,':',lSection,':'
   99001 FORMAT(6A1, "  ")

END FUNCTION write_binout
