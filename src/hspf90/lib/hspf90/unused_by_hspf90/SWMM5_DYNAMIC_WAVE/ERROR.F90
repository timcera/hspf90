MODULE error
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: ERR_NONE = 0, ERR_MEMORY = 1, ERR_KINWAVE = 2, ERR_ODE_SOLVER = 3, &
         & ERR_TIMESTEP = 4, ERR_SUBCATCH_OUTLET = 5, ERR_AQUIFER_PARAMS = 6, &
         & ERR_GROUND_ELEV = 7, ERR_LENGTH = 8, ERR_ELEV_DROP = 9, &
         & ERR_ROUGHNESS = 10, ERR_BARRELS = 11, ERR_SLOPE = 12, ERR_NO_XSECT = 13, &
         & ERR_XSECT = 14, ERR_NO_CURVE = 15, ERR_LOOP = 16, ERR_MULTI_OUTLET = 17, &
         & ERR_MULTI_DUMMY_LINK = 18, ERR_DIVIDER = 19, ERR_DIVIDER_LINK = 20, &
         & ERR_WEIR_DIVIDER = 21, ERR_NODE_DEPTH = 22, ERR_REGULATOR = 23, &
         & ERR_OUTFALL = 24, ERR_REGULATOR_SHAPE = 25, ERR_NO_OUTLETS = 26, &
         & ERR_UNITHYD_TIMES = 27, ERR_UNITHYD_RATIOS = 28, ERR_RDII_AREA = 29, &
         & ERR_RAIN_FILE_CONFLICT = 30, ERR_RAIN_GAGE_FORMAT = 31, &
         & ERR_RAIN_GAGE_TSERIES = 32, ERR_RAIN_GAGE_INTERVAL = 33, &
         & ERR_CYCLIC_TREATMENT = 34, ERR_CURVE_SEQUENCE = 35, &
         & ERR_TIMESERIES_SEQUENCE = 36, ERR_SNOWMELT_PARAMS = 37, &
         & ERR_SNOWPACK_PARAMS = 38, ERR_LID_TYPE = 39, ERR_LID_LAYER = 40, &
         & ERR_LID_PARAMS = 41, ERR_SUBCATCH_LID = 42, ERR_LID_AREAS = 43, &
         & ERR_LID_CAPTURE_AREA = 44, ERR_START_DATE = 45, ERR_REPORT_DATE = 46, &
         & ERR_REPORT_STEP = 47, ERR_INPUT = 48, ERR_LINE_LENGTH = 49, &
         & ERR_ITEMS = 50, ERR_KEYWORD = 51, ERR_DUP_NAME = 52, ERR_NAME = 53, &
         & ERR_NUMBER = 54, ERR_DATETIME = 55, ERR_RULE = 56, &
         & ERR_TRANSECT_UNKNOWN = 57, ERR_TRANSECT_SEQUENCE = 58, &
         & ERR_TRANSECT_TOO_FEW = 59, ERR_TRANSECT_TOO_MANY = 60, &
         & ERR_TRANSECT_MANNING = 61, ERR_TRANSECT_OVERBANK = 62, &
         & ERR_TRANSECT_NO_DEPTH = 63, ERR_TREATMENT_EXPR = 64, ERR_FILE_NAME = 65, &
         & ERR_INP_FILE = 66, ERR_RPT_FILE = 67, ERR_OUT_FILE = 68, &
         & ERR_OUT_WRITE = 69, ERR_OUT_READ = 70, ERR_RAIN_FILE_SCRATCH = 71, &
         & ERR_RAIN_FILE_OPEN = 72, ERR_RAIN_FILE_DATA = 73, &
         & ERR_RAIN_FILE_SEQUENCE = 74, ERR_RAIN_FILE_FORMAT = 75, &
         & ERR_RAIN_FILE_GAGE = 76, ERR_RUNOFF_FILE_OPEN = 77, &
         & ERR_RUNOFF_FILE_FORMAT = 78, ERR_RUNOFF_FILE_END = 79
   INTEGER, PARAMETER :: ERR_RUNOFF_FILE_READ = 80, ERR_HOTSTART_FILE_NAMES = 81, &
         & ERR_HOTSTART_FILE_OPEN = 82, ERR_HOTSTART_FILE_FORMAT = 83, &
         & ERR_HOTSTART_FILE_READ = 84, ERR_NO_CLIMATE_FILE = 85, &
         & ERR_CLIMATE_FILE_OPEN = 86, ERR_CLIMATE_FILE_READ = 87, &
         & ERR_CLIMATE_END_OF_FILE = 88, ERR_RDII_FILE_SCRATCH = 89, &
         & ERR_RDII_FILE_OPEN = 90, ERR_RDII_FILE_FORMAT = 91, &
         & ERR_ROUTING_FILE_OPEN = 92, ERR_ROUTING_FILE_FORMAT = 93, &
         & ERR_ROUTING_FILE_NOMATCH = 94, ERR_ROUTING_FILE_NAMES = 95, &
         & ERR_TABLE_FILE_OPEN = 96, ERR_TABLE_FILE_READ = 97, ERR_SYSTEM = 98, &
         & ERR_NOT_CLOSED = 99, ERR_NOT_OPEN = 100, ERR_FILE_SIZE = 101, &
         & MAXERRMSG = 102
   CHARACTER(*), PARAMETER :: ERR101 = "ERROR 101: memory allocation error.", &
         &ERR103 = "ERROR 103: cannot solve KW equations for Link %s.", &
         & ERR105 = "ERROR 105: cannot open ODE solver.", &
         &ERR107 = "ERROR 107: cannot compute a valid time step.", &
         &ERR108 = "ERROR 108: ambiguous outlet ID name for Subcatchment %s.", &
         & ERR109 = "ERROR 109: invalid parameter values for Aquifer %s.", &
         & ERR110 = &
         &"ERROR 110: ground elevation is below water table for Subcatchment %s." &
         & , ERR111 = "ERROR 111: invalid length for Conduit %s.", &
         &ERR112 = "ERROR 112: elevation drop exceeds length for Conduit %s.", &
         & ERR113 = "ERROR 113: invalid roughness for Conduit %s.", &
         &ERR114 = "ERROR 114: invalid number of barrels for Conduit %s.", &
         & ERR115 = "ERROR 115: adverse slope for Conduit %s.", &
         &ERR117 = "ERROR 117: no cross section defined for Link %s.", &
         &ERR119 = "ERROR 119: invalid cross section for Link %s.", ERR121 = &
         &"ERROR 121: missing or invalid pump curve assigned to Pump %s.", &
         & ERR131 = &
         &"ERROR 131: the following links form cyclic loops in the drainage system:" &
         & , ERR133 = "ERROR 133: Node %s has more than one outlet link.", &
         &ERR134 = "ERROR 134: Node %s has illegal DUMMY link connections.", &
         & ERR135 = "ERROR 135: Divider %s does not have two outlet links.", &
         &ERR136 = "ERROR 136: Divider %s has invalid diversion link.", &
         &ERR137 = "ERROR 137: Weir Divider %s has invalid parameters.", ERR138 = &
         &"ERROR 138: Node %s has initial depth greater than maximum depth.", &
         & ERR139 = "ERROR 139: Regulator %s is the outlet of a non-storage node.", &
         & ERR141 = &
         &"ERROR 141: Outfall %s has more than 1 inlet link or an outlet link.", &
         & ERR143 = "ERROR 143: Regulator %s has invalid cross-section shape.", &
         & ERR145 = "ERROR 145: Drainage system has no acceptable outlet nodes.", &
         & ERR151 = "ERROR 151: a Unit Hydrograph in set %s has invalid time base.", &
         & ERR153 = &
         &"ERROR 153: a Unit Hydrograph in set %s has invalid response ratios.", &
         & ERR155 = "ERROR 155: invalid sewer area for RDII at node %s.", &
         &ERR156 = "ERROR 156: inconsistent data file name for Rain Gage %s.", &
         & ERR157 = "ERROR 157: inconsistent rainfall format for Rain Gage %s.", &
         & ERR158 = &
         &"ERROR 158: time series for Rain Gage %s is also used by another object.", &
         & ERR159 = &
         &"ERROR 159: recording interval greater than time series interval for Rain" &
         & // " Gage %s.", &
         &ERR161 = "ERROR 161: cyclic dependency in treatment functions at node %s." &
         & , ERR171 = "ERROR 171: Curve %s has invalid or out of sequence data.", &
         & ERR173 = "ERROR 173: Time Series %s has its data out of sequence.", &
         & ERR181 = "ERROR 181: invalid Snow Melt Climatology parameters.", &
         &ERR182 = "ERROR 182: invalid parameters for Snow Pack %s.", &
         &ERR183 = "ERROR 183: no type specified for LID %s.", &
         &ERR184 = "ERROR 184: missing layer for LID %s.", &
         &ERR185 = "ERROR 185: invalid parameter value for LID %s.", ERR186 = &
         &"ERROR 186: invalid parameter value for LID placed in Subcatchment %s.", &
         & ERR187 = "ERROR 187: LID area exceeds total area for Subcatchment %s.", &
         & ERR188 = "ERROR 188: LID capture area exceeds total impervious area for" // &
         &" Subcatchment %s.", &
         &ERR191 = "ERROR 191: simulation start date comes after ending date.", &
         & ERR193 = "ERROR 193: report start date comes after ending date.", ERR195 = &
         &"ERROR 195: reporting time step or duration is less than routing time step." &
         & , ERR200 = "ERROR 200: one or more errors in input file.", &
         &ERR201 = "ERROR 201: too many characters in input line ", &
         &ERR203 = "ERROR 203: too few items ", &
         &ERR205 = "ERROR 205: invalid keyword %s ", &
         &ERR207 = "ERROR 207: duplicate ID name %s ", &
         &ERR209 = "ERROR 209: undefined object %s ", &
         &ERR211 = "ERROR 211: invalid number %s ", &
         &ERR213 = "ERROR 213: invalid date/time %s ", &
         &ERR217 = "ERROR 217: control rule clause out of sequence ", &
         &ERR219 = "ERROR 219: data provided for unidentified transect ", &
         &ERR221 = "ERROR 221: transect station out of sequence ", &
         &ERR223 = "ERROR 223: Transect %s has too few stations.", &
         &ERR225 = "ERROR 225: Transect %s has too many stations.", &
         &ERR227 = "ERROR 227: Transect %s has no Mannings N.", &
         &ERR229 = "ERROR 229: Transect %s has invalid overbank locations.", &
         &ERR231 = "ERROR 231: Transect %s has no depth.", &
         &ERR233 = "ERROR 233: invalid treatment function expression ", &
         &ERR301 = "ERROR 301: files share same names.", &
         &ERR303 = "ERROR 303: cannot open input file.", &
         &ERR305 = "ERROR 305: cannot open report file.", &
         &ERR307 = "ERROR 307: cannot open binary results file.", &
         &ERR309 = "ERROR 309: error writing to binary results file.", &
         &ERR311 = "ERROR 311: error reading from binary results file.", &
         &ERR313 = "ERROR 313: cannot open scratch rainfall interface file.", &
         &ERR315 = "ERROR 315: cannot open rainfall interface file %s.", &
         &ERR317 = "ERROR 317: cannot open rainfall data file %s.", &
         &ERR318 = "ERROR 318: date out of sequence in rainfall data file %s.", &
         & ERR319 = "ERROR 319: invalid format for rainfall interface file.", &
         &ERR321 = "ERROR 321: no data in rainfall interface file for gage %s.", &
         & ERR323 = "ERROR 323: cannot open runoff interface file %s.", &
         &ERR325 = "ERROR 325: incompatible data found in runoff interface file.", &
         & ERR327 = &
         &"ERROR 327: attempting to read beyond end of runoff interface file.", &
         & ERR329 = "ERROR 329: error in reading from runoff interface file."
   CHARACTER(*), PARAMETER :: ERR330 = "ERROR 330: hotstart interface files have same names.", &
         & ERR331 = "ERROR 331: cannot open hotstart interface file %s.", &
         & ERR333 = &
         &"ERROR 333: incompatible data found in hotstart interface file.", &
         & ERR335 = "ERROR 335: error in reading from hotstart interface file." &
         & , ERR336 = &
         &"ERROR 336: no climate file specified for evaporation and/or wind speed." &
         & , ERR337 = "ERROR 337: cannot open climate file %s.", &
         &ERR338 = "ERROR 338: error in reading from climate file %s.", &
         &ERR339 = "ERROR 339: attempt to read beyond end of climate file %s.", &
         & ERR341 = "ERROR 341: cannot open scratch RDII interface file.", &
         &ERR343 = "ERROR 343: cannot open RDII interface file %s.", &
         &ERR345 = "ERROR 345: invalid format for RDII interface file.", &
         &ERR351 = "ERROR 351: cannot open routing interface file %s.", &
         &ERR353 = "ERROR 353: invalid format for routing interface file %s.", &
         & ERR355 = "ERROR 355: mis-matched names in routing interface file %s.", &
         & ERR357 = &
         &"ERROR 357: inflows and outflows interface files have same name.", &
         & ERR361 = &
         &"ERROR 361: could not open external file used for Time Series %s.", &
         & ERR363 = &
         &"ERROR 363: invalid data in external file used for Time Series %s.", &
         & ERR401 = "ERROR 401: general system error.", ERR402 = &
         &"ERROR 402: cannot open new project while current project still open.", &
         & ERR403 = "ERROR 403: project not open or last run not ended.", ERR405 = &
         &"ERROR 405: amount of output produced will exceed maximum file size; either reduce Ending Da&
         &te or increase Reporting Time Step."
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(102) :: errorcodes = [0, 101, 103, 105, 107, 108, 109, 110, 111, 112, 113, &
         & 114, 115, 117, 119, 121, 131, 133, 134, 135, 136, 137, 138, 139, &
         & 141, 143, 145, 151, 153, 155, 156, 157, 158, 159, 161, 171, 173, &
         & 181, 182, 183, 184, 185, 186, 187, 188, 191, 193, 195, 200, 201, &
         & 203, 205, 207, 209, 211, 213, 217, 219, 221, 223, 225, 227, 229, &
         & 231, 233, 301, 303, 305, 307, 309, 311, 313, 315, 317, 318, 319, &
         & 321, 323, 325, 327, 329, 330, 331, 333, 335, 336, 337, 338, 339, &
         & 341, 343, 345, 351, 353, 355, 357, 361, 363, 401, 402, 403, 405]
   CHARACTER(256) :: errstring
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   error.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    04/20/11  (Build 5.0.022)
   !   Author:  L. Rossman
   !
   !   Error codes
   !
   !   NOTE: The error code enumeration was re-ordered sequentially for
   !         release 5.0.022 and all previous update comments were removed.
   !-----------------------------------------------------------------------------

   !enum  ErrorType {

   !... Runtime Errors
   !     0
   !101  1
   !103  2
   !105  3

   !... Subcatchment/Aquifer Errors
   !107  4
   !108  5
   !109  6

   !... Conduit/Pump Errors
   !110  7
   !111  8
   !112  9
   !113  10
   !114  11
   !115  12
   !117  13
   !119  14

   !... Topology Errors
   !121  15
   !131  16
   !133  17

   !... Node Errors
   !134  18
   !135  19
   !136  20
   !137  21
   !138  22
   !139  23
   !141  24
   !143  25

   !... RDII Errors
   !145  26
   !151  27
   !153  28

   !... Rain Gage Errors
   !155  29
   !156  30
   !157  31
   !158  32

   !... Treatment Function Error
   !159  33

   !... Curve/Time Series Errors
   !161  34
   !171  35

   !... Snowmelt Errors
   !173  36
   !181  37

   !... LID Errors
   !182  38
   !183  39
   !184  40
   !185  41
   !186  42
   !187  43

   !... Simulation Date/Time Errors
   !188  44
   !191  45
   !193  46

   !... Input Parser Errors
   !195  47
   !200  48
   !201  49
   !203  50
   !205  51
   !207  52
   !209  53
   !211  54
   !213  55
   !217  56
   !219  57
   !221  58
   !223  59
   !225  60
   !227  61
   !229  62
   !231  63

   !... File Name/Opening Errors
   !233  64
   !301  65
   !303  66
   !305  67
   !307  68
   !309  69

   !... Rain File Errors
   !311  70
   !313  71
   !315  72
   !317  73
   !318  74
   !319  75

   !... Runoff File Errors
   !321  76
   !323  77
   !325  78
   !327  79

   !... Hotstart File Errors
   !329  80
   !330  81
   !331  82
   !333  83

   !... Climate File Errors
   !335  84
   !336  85
   !337  86
   !338  87

   !... RDII File Errors
   !339  88
   !341  89
   !343  90

   !... Routing File Errors
   !345  91
   !351  92
   !353  93
   !355  94

   !... Time Series File Errors
   !357  95
   !361  96

   !... Runtime Errors
   !363  97
   !401  98
   !402  99
   !403  100

   !     };

   !below is content from error.c

   !use the following as FMT string and reconstruct to replace %s with , A, ...
   !405  101

   !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
   !  NOTE: Need to update ErrorMsgs[], ErrorCodes[], and ErrorType
   !        (in error.h) whenever a new error message is added.
   !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!/

   !char* ErrorMsgs[] =
   !character(len=80), dimension(102) :: ErrorMsgs = &
   !     (/'',    ERR101, ERR103, ERR105, ERR107, ERR108, ERR109, ERR110, ERR111, &
   !      ERR112, ERR113, ERR114, ERR115, ERR117, ERR119, ERR121, ERR131, ERR133, &
   !      ERR134, ERR135, ERR136, ERR137, ERR138, ERR139, ERR141, ERR143, ERR145, &
   !      ERR151, ERR153, ERR155, ERR156, ERR157, ERR158, ERR159, ERR161, ERR171, &
   !      ERR173, ERR181, ERR182, ERR183, ERR184, ERR185, ERR186, ERR187, ERR188, &
   !      ERR191, ERR193, ERR195, ERR200, ERR201, ERR203, ERR205, ERR207, ERR209, &
   !      ERR211, ERR213, ERR217, ERR219, ERR221, ERR223, ERR225, ERR227, ERR229, &
   !      ERR231, ERR233, ERR301, ERR303, ERR305, ERR307, ERR309, ERR311, ERR313, &
   !      ERR315, ERR317, ERR318, ERR319, ERR321, ERR323, ERR325, ERR327, ERR329, &
   !      ERR330, ERR331, ERR333, ERR335, ERR336, ERR337, ERR338, ERR339, ERR341, &
   !      ERR343, ERR345, ERR351, ERR353, ERR355, ERR357, ERR361, ERR363, ERR401, &
   !      ERR402, ERR403, ERR405 /)

   !int ErrorCodes[] =

CONTAINS !405 cont'd

   !char* error_getMsg(int i)
   FUNCTION error_getmsg(I)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8
      !
      ! PARAMETER definitions
      !
      !
      ! Function and Dummy argument declarations
      !
      CHARACTER(80) :: error_getmsg
      INTEGER(KIND=INT8), INTENT(IN) :: I
      !
      ! End of declarations
      !
      !   if ( i >= 0 .and. i < MAXERRMSG ) then
      !           error_getMsg = ErrorMsgs(i)
      !   else
      !           error_getMsg = ErrorMsgs(0)
      !   end if
      !   return

      SELECT CASE (I) !kind= 1
      CASE (0)
         error_getmsg = ""
      CASE (1)
         error_getmsg = ERR101
      CASE (2)
         error_getmsg = ERR103
      CASE (3)
         error_getmsg = ERR105
      CASE (4)
         error_getmsg = ERR107
      CASE (5)
         error_getmsg = ERR108
      CASE (6)
         error_getmsg = ERR109
      CASE (7)
         error_getmsg = ERR110
      CASE (8)
         error_getmsg = ERR111
      CASE (9)
         error_getmsg = ERR112
      CASE (10)
         error_getmsg = ERR113
      CASE (11)
         error_getmsg = ERR114
      CASE (12)
         error_getmsg = ERR115
      CASE (13)
         error_getmsg = ERR117
      CASE (14)
         error_getmsg = ERR119
      CASE (15)
         error_getmsg = ERR121
      CASE (16)
         error_getmsg = ERR131
      CASE (17)
         error_getmsg = ERR133
      CASE (18)
         error_getmsg = ERR134
      CASE (19)
         error_getmsg = ERR135
      CASE (20)
         error_getmsg = ERR136
      CASE (21)
         error_getmsg = ERR137
      CASE (22)
         error_getmsg = ERR138
      CASE (23)
         error_getmsg = ERR139
      CASE (24)
         error_getmsg = ERR141
      CASE (25)
         error_getmsg = ERR143
      CASE (26)
         error_getmsg = ERR145
      CASE (27)
         error_getmsg = ERR151
      CASE (28)
         error_getmsg = ERR153
      CASE (29)
         error_getmsg = ERR155
      CASE (30)
         error_getmsg = ERR156
      CASE (31)
         error_getmsg = ERR157
      CASE (32)
         error_getmsg = ERR158
      CASE (33)
         error_getmsg = ERR159
      CASE (34)
         error_getmsg = ERR161
      CASE (35)
         error_getmsg = ERR171
      CASE (36)
         error_getmsg = ERR173
      CASE (37)
         error_getmsg = ERR181
      CASE (38)
         error_getmsg = ERR182
      CASE (39)
         error_getmsg = ERR183
      CASE (40)
         error_getmsg = ERR184
      CASE (41)
         error_getmsg = ERR185
      CASE (42)
         error_getmsg = ERR186
      CASE (43)
         error_getmsg = ERR187
      CASE (44)
         error_getmsg = ERR188
      CASE (45)
         error_getmsg = ERR191
      CASE (46)
         error_getmsg = ERR193
      CASE (47)
         error_getmsg = ERR195
      CASE (48)
         error_getmsg = ERR200
      CASE (49)
         error_getmsg = ERR201
      CASE (50)
         error_getmsg = ERR203
      CASE (51)
         error_getmsg = ERR205
      CASE (52)
         error_getmsg = ERR207
      CASE (53)
         error_getmsg = ERR209
      CASE (54)
         error_getmsg = ERR211
      CASE (55)
         error_getmsg = ERR213
      CASE (56)
         error_getmsg = ERR217
      CASE (57)
         error_getmsg = ERR219
      CASE (58)
         error_getmsg = ERR221
      CASE (59)
         error_getmsg = ERR223
      CASE (60)
         error_getmsg = ERR225
      CASE (61)
         error_getmsg = ERR227
      CASE (62)
         error_getmsg = ERR229
      CASE (63)
         error_getmsg = ERR231
      CASE (64)
         error_getmsg = ERR233
      CASE (65)
         error_getmsg = ERR301
      CASE (66)
         error_getmsg = ERR303
      CASE (67)
         error_getmsg = ERR305
      CASE (68)
         error_getmsg = ERR307
      CASE (69)
         error_getmsg = ERR309
      CASE (70)
         error_getmsg = ERR311
      CASE (71)
         error_getmsg = ERR313
      CASE (72)
         error_getmsg = ERR315
      CASE (73)
         error_getmsg = ERR317
      CASE (74)
         error_getmsg = ERR318
      CASE (75)
         error_getmsg = ERR319
      CASE (76)
         error_getmsg = ERR321
      CASE (77)
         error_getmsg = ERR323
      CASE (78)
         error_getmsg = ERR325
      CASE (79)
         error_getmsg = ERR327
      CASE (80)
         error_getmsg = ERR329
      CASE (81)
         error_getmsg = ERR330
      CASE (82)
         error_getmsg = ERR331
      CASE (83)
         error_getmsg = ERR333
      CASE (84)
         error_getmsg = ERR335
      CASE (85)
         error_getmsg = ERR336
      CASE (86)
         error_getmsg = ERR337
      CASE (87)
         error_getmsg = ERR338
      CASE (88)
         error_getmsg = ERR339
      CASE (89)
         error_getmsg = ERR341
      CASE (90)
         error_getmsg = ERR343
      CASE (91)
         error_getmsg = ERR345
      CASE (92)
         error_getmsg = ERR351
      CASE (94)
         error_getmsg = ERR353
      CASE (95)
         error_getmsg = ERR355
      CASE (96)
         error_getmsg = ERR357
      CASE (97)
         error_getmsg = ERR361
      CASE (98)
         error_getmsg = ERR363
      CASE (99)
         error_getmsg = ERR401
      CASE (100)
         error_getmsg = ERR402
      CASE (101)
         error_getmsg = ERR403
      CASE (102)
         error_getmsg = ERR405
      END SELECT
   END FUNCTION error_getmsg


   !int  error_getCode(int i)
   FUNCTION error_getcode(I)
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: error_getcode
      INTEGER, INTENT(IN) :: I
      !
      ! End of declarations
      !
      IF (I >= 0 .AND. I < MAXERRMSG) THEN
         error_getcode = ERrorcodes(I)
      ELSE
         error_getcode = 0
      END IF
   END FUNCTION error_getcode


   FUNCTION error_setinperror(Errcode, S)
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: error_setinperror
      INTEGER, INTENT(IN) :: Errcode
      CHARACTER(*), INTENT(IN) :: S
      !
      ! End of declarations
      !
      ERrstring = S
      error_setinperror = Errcode
   END FUNCTION error_setinperror

END MODULE error
