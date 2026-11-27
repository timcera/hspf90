!

SUBROUTINE ginst(Wkid, Stdnr, Lstr, Istr, Pet, Xmin, Xmax, Ymin, Ymax, Buflen, Inipos, Ldr, &
      & Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ldr
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Stdnr
   INTEGER, INTENT(IN) :: Lstr
   CHARACTER(80), INTENT(IN) :: Istr
   INTEGER, INTENT(IN) :: Pet
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(IN) :: Inipos
   CHARACTER(80), INTENT(OUT), DIMENSION(Ldr) :: Datrec
   !
   ! End of declarations
   !

   !     + + + purpose + + +
   !     initialize string (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     STDNR  - string device number
   !     LSTR   - length of initial string
   !     ISTR   - initial string
   !     PET    - prompt echo type
   !     XMIN   - echo area in device coordinates
   !     XMAX   - echo area in device coordinates
   !     YMIN   - echo area in device coordinates
   !     YMAX   - echo area in device coordinates
   !     BUFLEN - initial buffer size
   !     INIPOS - initial cursor position
   !     LDR    - dimension of data record array
   !     DATREC - data record

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GINST:"

END SUBROUTINE ginst


SUBROUTINE gqsts(Wkid, Stdnr, Mldr, Errind, Mode, Esw, Lostr, Istr, Pet, Earea, Buflen, Inipos, &
      & Ldr, Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mldr
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Stdnr
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Mode
   INTEGER, INTENT(OUT) :: Esw
   INTEGER, INTENT(OUT) :: Lostr
   CHARACTER(80), INTENT(OUT) :: Istr
   INTEGER, INTENT(OUT) :: Pet
   REAL, INTENT(OUT), DIMENSION(4) :: Earea
   INTEGER, INTENT(OUT) :: Buflen
   INTEGER, INTENT(OUT) :: Inipos
   INTEGER, INTENT(OUT) :: Ldr
   CHARACTER(80), INTENT(OUT), DIMENSION(Mldr) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire choice device state (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     STDNR  - string device number
   !     MLDR   - dimension of data record array
   !     ERRIND - error indicator
   !     MODE   - operating mode (GREQU, GSAMPL, GEVENT)
   !     ESW    - echo switch (GNECHO, GECHO)
   !     LOSTR  - number of characters returned
   !     ISTR   - initial string
   !     PET    - prompt echo type
   !     EAREA  - echo area in device coordinates - XMIN, XMAX, YMIN, YMAX
   !     BUFLEN - initial buffer size
   !     INIPOS - initial cursor position
   !     LDR    - number of array elements used in data record
   !     DATREC - data record

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GQSDS:"

END SUBROUTINE gqsts


SUBROUTINE gqlcs(Wkid, Lcdnr, Type, Mldr, Errind, Mode, Esw, Tnr, Ipx, Ipy, Pet, Earea, Ldr, &
      & Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mldr
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Lcdnr
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Mode
   INTEGER, INTENT(OUT) :: Esw
   INTEGER, INTENT(OUT) :: Tnr
   REAL, INTENT(OUT) :: Ipx
   REAL, INTENT(OUT) :: Ipy
   INTEGER, INTENT(OUT) :: Pet
   REAL, INTENT(OUT), DIMENSION(4) :: Earea
   INTEGER, INTENT(OUT) :: Ldr
   CHARACTER(80), INTENT(OUT), DIMENSION(Mldr) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire locator device state (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     LCDNR  - locator device number
   !     TYPE   - type of returned values (GSET, GREALI)
   !     MLDR   - dimension of data record array
   !     ERRIND - error indicator
   !     MODE   - operating mode (GREQU, GSAMPL, GEVENT)
   !     ESW    - echo switch (GNECHO, GECHO)
   !     TNR    - initial normalization transformation number
   !     IPX    - initial locator position (wc) X
   !     IPY    - initial locator position (wc) Y
   !     PET    - prompt echo type
   !     EAREA  - echo area in device coordinates - XMIN, XMAX, YMIN, YMAX
   !     LDR    - number of array elements used in data record
   !     DATREC - data record

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GQLCS:"

END SUBROUTINE gqlcs


SUBROUTINE gqdlc(Wtype, Devno, N, Mldr, Errind, Dpx, Dpy, Ol, Pet, Earea, Ldr, Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mldr
   INTEGER, INTENT(IN) :: Wtype
   INTEGER, INTENT(IN) :: Devno
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Dpx
   REAL, INTENT(OUT) :: Dpy
   INTEGER, INTENT(OUT) :: Ol
   INTEGER, INTENT(OUT) :: Pet
   REAL, INTENT(OUT), DIMENSION(4) :: Earea
   INTEGER, INTENT(OUT) :: Ldr
   CHARACTER(80), INTENT(OUT), DIMENSION(Mldr) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire default locator device data (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WTYPE  - workstation type
   !     DEVNO  - logical input device number
   !     N      - list element requested
   !     MLDR   - dimension of data record array
   !     ERRIND - error indicator
   !     DPX    - default initial locator position X
   !     DPY    - default initial locator position Y
   !     OL     - number of available prompt/echo types
   !     PET    - Nth element of prompt echo type
   !     EAREA  - echo area in device coordinates - XMIN, XMAX, YMIN, YMAX
   !     LDR    - number of array elements used in data record
   !     DATREC - data record

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GQDLC:", Wtype, Devno, N, Mldr

   Errind = 0

END SUBROUTINE gqdlc


SUBROUTINE gslcm(Wkid, Lcdnr, Mode, Esw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Lcdnr
   INTEGER, INTENT(IN) :: Mode
   INTEGER, INTENT(IN) :: Esw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set locator mode (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     LCDNR  - locator device number
   !     MODE   - operating mode (GREQU, GSAMPL, GEVENT)
   !     ESW    - echo switch (GNECHO, GECHO)

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GSLCM:", Wkid, Lcdnr, Mode, Esw

END SUBROUTINE gslcm


SUBROUTINE gsds(Wkid, Defmod, Regmod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Defmod
   INTEGER, INTENT(IN) :: Regmod
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set deferral state (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     DEFMOD - deferral mode (GASAP,GBNIG,GBNIL,GASTI)
   !     REGMOD - implicit regeneration mode

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GSDS :", Wkid, Defmod, Regmod

END SUBROUTINE gsds


SUBROUTINE gspkm(Wkid, Pkdnr, Mode, Esw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Pkdnr
   INTEGER, INTENT(IN) :: Mode
   INTEGER, INTENT(IN) :: Esw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set pick mode (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     PKDNR  - pick device number
   !     MODE   - operating mode (GREQU, GSAMPL, GEVENT)
   !     ESW    - echo switch (GNECHO, GECHO)

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GSPKM:", Wkid, Pkdnr, Mode, Esw

END SUBROUTINE gspkm


SUBROUTINE gsstm(Wkid, Stdnr, Mode, Esw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Stdnr
   INTEGER, INTENT(IN) :: Mode
   INTEGER, INTENT(IN) :: Esw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set string mode (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     STDNR  - string device number
   !     MODE   - operating mode (GREQU, GSAMPL, GEVENT)
   !     ESW    - echo switch (GNECHO, GECHO)

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GSSTM:", Wkid, Stdnr, Mode, Esw

END SUBROUTINE gsstm


SUBROUTINE grqst(Wkid, Stdnr, Stat, Lostr, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Stdnr
   INTEGER, INTENT(OUT) :: Stat
   INTEGER, INTENT(OUT) :: Lostr
   CHARACTER(80), INTENT(OUT) :: Str
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     request string (DOES NOT WORK)

   !     + + + DUMMY ARGUEMTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier
   !     STDNR  - string device number
   !     STAT   - status (GNONE, GOK)
   !     LOSTR  - number of cahracters returned
   !     STR    - character string

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GRQST:"

END SUBROUTINE grqst


SUBROUTINE gqnt(Ntnr, Errind, Window, Viewpt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ntnr
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT), DIMENSION(4) :: Window
   REAL, INTENT(OUT), DIMENSION(4) :: Viewpt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire normalization transformation (DOES NOT WORK)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NTNR   - normalization transformation number
   !     ERRIND - error indicator
   !     WINDOW - window limits in world coords (XMIN,XMAX,YMIN,YMAX)
   !     VIEWPT - viewprt lim in normalized dev coord(XMIN,XMAX,YMIN,YMAX)

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GQNT :"

END SUBROUTINE gqnt


SUBROUTINE gsvpip(Tnr, Rtnr, Relpri)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tnr
   INTEGER, INTENT(IN) :: Rtnr
   INTEGER, INTENT(IN) :: Relpri
   !
   ! End of declarations
   !

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TNR    - transformation number
   !     RTNR   - reference transformation number
   !     RELPRI - relative priority (GHIGHR,GLOWER)

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GSVPIP:", Tnr, Rtnr, Relpri

END SUBROUTINE gsvpip


SUBROUTINE gurec(Ldr, Datrec, Iil, Irl, Isl, Errind, Il, Ia, Rl, Ra, Sl, Lstr, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ldr
   INTEGER, INTENT(IN) :: Iil
   INTEGER, INTENT(IN) :: Irl
   INTEGER, INTENT(IN) :: Isl
   CHARACTER(80), INTENT(IN), DIMENSION(Ldr) :: Datrec
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Il
   INTEGER, INTENT(OUT), DIMENSION(Iil) :: Ia
   INTEGER, INTENT(OUT) :: Rl
   REAL, INTENT(OUT), DIMENSION(Irl) :: Ra
   INTEGER, INTENT(OUT) :: Sl
   INTEGER, INTENT(OUT), DIMENSION(Isl) :: Lstr
   CHARACTER(80), INTENT(OUT), DIMENSION(Isl) :: Str
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     unpack data record (DOES NOT WORK)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LDR    - number of array elements used in DATREC
   !     DATREC - data record
   !     IIL    - dimension of integer array
   !     IRL    - dimension of real array
   !     ISL    - dimension of character array
   !     ERRIND - error indicator (zero if no error)
   !     IL     - number of integer entries
   !     IA     - array containing integer entries
   !     RL     - number of real entries
   !     RA     - array containing real entries
   !     SL     - number of character string entries
   !     LSTR   - length of each character string entry
   !     STR    - character string entries

   !     + + + END SPECICIFICATIONS + + +

   WRITE(99, *) "GKS:GUREC:", Ldr, Datrec, Iil, Irl, Isl

END SUBROUTINE gurec
