SUBROUTINE zinit

   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSKZ.H'
   INCLUDE 'ZDSSBZ.H'
   INCLUDE 'ZDSSLZ.H'
   INCLUDE 'ZDSSCZ.H'
   INCLUDE 'ZDSSNZ.H'
   INCLUDE 'ZDSSIZ.H'
   INCLUDE 'ZDSSMZ.H'
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Local variable declarations
   !
   INTEGER :: i, kres, nmxprt
   EXTERNAL bkdatw, hec_abort, when
   !
   ! End of declarations
   !

   !     Initialize all parameters required for DSS Software

   !     DSS File Structure Level 6:  Written by Bill Charley and
   !                                  Art Pabst, HEC 1988

   !     In the DSS Software (subroutines that begin with the letter 'Z')
   !     Variables that begin with the letter 'K' are pointers
   !     Variables that begin with the letter 'C' are character variables
   !     Variables that begin with the letter 'L' are logicals
   !     Variables that begin with the letter 'N' are often counters, or
   !        string lenghts
   !     Other variables follow standard FORTRAN defaults

   !     File Structure:
   !        Level 6 has two file structures.  The first is the default
   !     one, designed for files that are dynamic with regards to the
   !     number of records they may contain.  The second is for more
   !     stable data bases, where the number of records are pretty
   !     constant (e.g., a district Master Data Base).
   !        In the first structure, the first part of the file (224 words)
   !     contains the permanent section of file.  This contains information
   !     such as the number of records, file size, file structure, last
   !     written date and time, etc.  Following the permanent section is a
   !     "hash table", whose lenght is twice the hash size (settable by
   !     the ZSET "SIZE" parameter.  Following this is a block of "pathname
   !     bins" (about 20 bins per block), then a data area.  As a file
   !     grows, more bins are added to the end of the file, as needed.
   !        Data is stored or retrieved in the following manner:
   !     The subroutine ZHASH computes a hash code from the pathname
   !     (always the same for the same pathname), a number between one and
   !     the hash size.  This number indexes a position in the hash table
   !     which points (with a two word address) to a pathname bin.  The
   !     software reads this bin and searches it for the pathname (a bin
   !     may contain 6 or 7 pathnames).  If found, an associated address
   !     points to the data location.  If not found, an address points
   !     to an over flow bin which is read and searched, until there
   !     are no more pathnames for this hash code.  Ideally, there should
   !     be few over flow bins.
   !        The second file structure is similar to the first, except that
   !     there is no hash table.  Instead, a pathname bin is reserved for
   !     each possible hash code.  Thus on opening a new file, the file
   !     is somewhat large (with reserved bins), but one less disk access
   !     is needed (no hash table) when accessing data.

   !  DSS File Structure:
   !        1.  Root (Perm) area
   !        2.  Index Table (optional)
   !        3.  Pathname Bin Block
   !        4.  Data Area
   !        5.  Additional Pathname Bins
   !        6.  Additional Data Area
   !        7.  etc.

   !  Description of Root (Perm) Area:
   !     The root area identifies the file as a DSS file, and
   !     contains information such as the version number, file
   !     size, last written date, etc..
   !        1.  KDSS    the identifier 'ZDSS'
   !        2.  KNRECS  number of records in file
   !        3.  KSEQNO  catalog sequence number
   !        4.  KHSIZE  The Hash size code from ZFSIZE
   !        5.  KVERS   DSS version '6-AA'
   !        6.  KFSIZE  File size in words
   !        7.  KDEAD   Amount of dead space
   !        8.  KCREAT  File creation date
   !        9.  KLWDAT  Last written date
   !       10.  KLWTIM  Last written time
   !       11.  KTAGBK  The address of the tag-hash code block
   !       12.  KHASH   Maximum Hash value (e.g., 512)
   !       13.  KTABLE  Flag if hash table used:
   !                      1:  Table
   !                      2:  No table (go directly to path bins)
   !       14.  KBNBLK  Number of path bins per block (e.g., 16)
   !       15.  KBNREM  Number of bins remaining in current block
   !       16.  KBNSIZ  Size of each bin (in words) (e.g., 224)
   !       17.  KAFBIN  Address of the first bin in file
   !       18.  KANBIN  Address of the next available bin
   !       19.  KTAGS   Record tag scheme
   !     The following 5 are for file effiency information only
   !       20.  KBINS   Number of bins used
   !       21.  KHUSED  Number of hash codes used
   !       22.  KBOVER  Number of bins that have overflowed
   !       23.  KMAXPH  Maximum number of pathnames for any one hash code
   !       24.  KMAXHC  The hash code for KMAXPH
   !       25.  KCOMPI  The address of compression information
   !       26.  KCOMPN  The length of the compression information
   !       27.  KITSIN  The amount to increment an irreg. T.S. block by
   !       28.  KITSDA is the minimum block size for the I.T.S. day block
   !       29.  KITSMO is the minimum block size a month block
   !       30.  KITSYE is the minimum block size a year block
   !       31.  KITSDE is the minimum block size a decade block
   !       32.  KITSCE is the minimum block size a century block
   !       33.  KFPASS is the file (super user's) password
   !       34.  KMXPRT is the maximum part lengths for all pathnames
   !       35.  unused

   !  Index Table:
   !     This contains the addresses for the pathname bins corresponding
   !     to the hash codes.  This table (if used) follows the root (perm)
   !     section and is the same length as the maximum number of hash codes
   !     For example:  If the maximum hash code is 512, (all pathnames will
   !     yield a hash code between 1 and 512), a pathnames hash code is
   !     looked up in the table to find the address of the pathname bin for
   !     that code.  The bin will contain all pathnames with that hash code
   !     and where that data lives.  (If the bin fills up, it points to a
   !     new (overflow) bin.  If the index table is not used
   !     (IFLTAB(KTABLE) = 2), then 512 bins would be written to the
   !     beginning of the file, and the hash code would point to the
   !     bin directly (on less read to access data, but alot more
   !     space taken up).

   !  Pathname Bins and Blocks:
   !     Several bins (e.g., 16) are stored together to make up one
   !     block.  Each BIN consists of:
   !        1.  KBSTAT  Status parameter:
   !                       = -1, Bin overflows into another bin
   !                       = 0, No more pathanmes for this hash
   !                       = 1, pathname follows
   !                       = 2, following pathname has been deleted
   !                       = 3, following pathname has been renamed
   !                       = 4, following pathname has been replaced
   !                            (deleted, then written over)
   !        2.  KBNPAT  Number of characters in this pathname
   !        3.  KBPATH  Pathname
   !        4.  KBAINF  Address of its infromation (and data) block
   !        5.  KBNHEA  Number of its header words
   !        6.  KBNDAT  Number of data words
   !        7.  KBLNDA  Logical number of data available e.g., uncompressed
   !        8.  KBTYPE  The data type (e.g., time-series)
   !        9.  KBTAG   Record tag id
   !       10.  KBHASH  The hash code used for this record
   !       11.  KBRES1  unused
   !        ... repeats for as many pathnames as will fit ...
   !        End-of-bin minus one.  Address of next BIN (for this hash)
   !        End-of-bin.  Address of next BLOCK (used for catalog only!)

   !  Data Area:
   !     Each record's data area contains an information (info) block,
   !     a header area, and the data.  In additon, there can be areas
   !     for data compression information, and data quality flags.
   !     The INFO block is comprised of the following:
   !        1.  KIFLAG  Flag (-9753) indicating info block
   !        2.  KISTAT  Status flag:
   !                       = -1, Data lives elsewhere (size increased)
   !                       = 1, pathname follows (status ok)
   !                       = 2, following pathname has been deleted
   !                       = 3, following pathname has been renamed
   !                       = 4, following pathname has been replaced
   !                            (deleted, then written over)
   !        3.  KINPAT  Number of characters in pathname
   !        4.  KIPATH  Pathname
   !        5.  KIPASS  Record Password
   !        6.  KIADAT  Address of data
   !        7.  KINDAT  Size of data
   !        8.  KILNDA  Logical number of data (e.g., uncompressed)
   !        9.  KIVER   Version of data (times written)
   !       10.  KIPROG  Name of program which (last) wrote this data.
   !       11.  KIDATE  Date last written to
   !       12.  KITIME  Time last written to
   !       13.  KITAG   Record tag id
   !       14.  KITYPE  Type of data (e.g., time-series)
   !       15.  KICOMP  Data compression flag
   !       16.  KIQUAL  Data quality flag (or alternative flag for data)
   !       17.  KIAIHE  Address of the internal header area (used to
   !                    store items like units)
   !       18.  KINIHE  Length of the internal header area
   !       19.  KIACHE  Address of the compression header area
   !       20.  KINCHE  Length of the compression header area
   !       21.  KIAUHE  Address of the User's header area
   !       22.  KINUHE  Length of the User's header area
   !       23.  KIPREC  Precision of data (0: undefined; 1: nearest
   !                    tenth; 2: nearest hundredth, etc.)
   !       24.  KIRES   Location reserved for future use

   !     Machine flags are set in columns 73-80.  These indicate if the
   !     line should be commented out or not.  The following flags
   !     are used:
   !        1.  H:  Harris
   !        2.  M:  Microsoft Fortran (DOS)
   !        3.  L:  Lahey Fortran (DOS)
   !        4.  u:  Unix (common to all unix machines)
   !        5.  l:  LPI Fortran (SCO Unix)
   !        6.  g:  Greenhills Fortran (Intergraph)
   !        7.  m:  Mips (CDC workstations)
   !        8.  c:  Cray (Unix)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     Iinitialize the block data (on Harris, a subroutine)
   !     CALL ZBKDAT

   !     Should the byte order be reversed?  (On "big-endian" workstations
   !     this should be set to -1 to switch byte orders in CHRHOL routines,
   !     in order to preserve file compatibility with Intel architecture.
   !     Be sure to check ZRREC and ZWREC for byte switching also.
   !     IWORD(4) = -1
   IWord(4) = 0

   !     Set the size and character parameters

   !     NCMW is the number of characters per machine word
   NCmw = IWord(1)
   !     NCPW is the number of characters per physical word
   NCpw = IWord(2)

   !     NWPW is the number of machine words per physical word
   NWpw = NCpw / NCmw

   !     Check that this common block was loaded correctly
   IF ((NCpw < 1) .OR. (NCpw > 10)) THEN
      IF (MUnit == 0) MUnit = 6
      WRITE(MUnit, 99001) NCpw
      99001 FORMAT(/" **** DSS **** Apparent installiation error in ZINIT", /, &
            &" Illegal Value for the number of characters per integer ", "word:", i8, /, &
            &" Check that block data ZBKDAT was loaded", /)
      CALL hec_abort
   END IF

   !     Set data type, first record version number to defaults
   IType = 0
   IComp = 0
   IQual = 0
   IBver = 1

   !     NRECL is the record length in bytes
   !     NRECL = NCPW * NBSIZE
   NRecl = NCpw * (NBSIZE + 1)

   !     NSECRC is the number of sectors
   !     On the Harris, the record size MUST always be a multiple of 112.
   NSecrc = (((NBSIZE * NWpw) - 1) / 112) + 1

   !     NTAGBK is the size of the tag-hash code block
   NTagbk = NBSIZE

   !     CPROG is the name of the program writing records to the file
   NProgc = 6
   NProg = (NProgc - 1) / NCpw + 1

   !     CDSS is the identifier 'ZDSS', indicating a DSS file
   CDss = "ZDSS"
   NDssc = 4
   NDss = (NDssc - 1) / NCpw + 1

   !     NVERS is the length of the version (level) number, set in ZBKDAT
   NVersc = 4
   NVers = (NVersc - 1) / NCpw + 1

   !     NTAGC is the number of characters for the record tag
   NTagc = 8
   NTag = (NTagc - 1) / NCpw + 1

   !     NCOMP is the length allocated in IFLTAB for data compression info
   NComp = 75

   !     NPFLAG is a flag indicating the start of a data information block
   NPflag = -9753

   !     JTAGFL is a flag indicating  the start of a tag-hash code block
   JTagfl = -8642

   !     JEOFFL is a flag indicating the end of the DSS file (written in
   !     the word just after the last word in the file).
   JEoffl = -9630

   !     Initialize read/write variables for the buffer common block
   DO i = 1, MXBUFF
      JCrec(i) = -1
      JWrite(i) = 0
      JMxrec(i) = 0
      LOckbf(i) = .FALSE.
   END DO
   JBuff = 0

   !     Set the current date and time
   CALL when(CDate, CTime)
   !     NDATEC and NTIMEC are the number of characters in CDATE and CTIME
   NDatec = 7
   NTimec = 8
   NDate = (NDatec - 1) / NCpw + 1
   NTime = (NTimec - 1) / NCpw + 1

   !     NPASSC is the number of characters in a password
   NPassc = 7
   NPass = ((NPassc - 1) / NCpw) + 1

   !     NMXPRT is the number of words to hold the maximum
   !     lenghts of the pathname parts (1 byte each)
   !     NMXPRT = ((6 - 1)/NCPW) + 1
   nmxprt = 2

   LDelet = .FALSE.
   LBwrit = .FALSE.
   IRenam = 0

   !     KEY1-3 are pointers to words in IFLTAB that should
   !     contain the KEY value (NKEY) after ZOPEN
   !     If they do not, then IFLTAB has become corrupted
   !     due to a program error (array overwritten).

   NKey = 13579

   !     Beginning of IFLTAB pointers

   !     KNV is the numerical version number (i.e., 6) so applications
   !     programs (DSSUTL) can quickly tell what version is being used
   KNv = 1

   KEy1 = KNv + 1

   !     KUNIT points to the unit number for this file.
   KUnit = KEy1 + 1

   !     KHANDL points to the handle for this file (similar to unit).
   KHandl = KUnit + 1

   !     KFILES points to the number of files that have been opened.
   KFiles = KHandl + 1

   !     KNAME points to the file name, for the PC only
   !     KNAME = KFILES + 1

   !     KMULT points to the multiple user access flag
   !     KMULT = KNAME + 16
   KMult = KFiles + 1

   !     KLOCK indicates if this file is currently locked
   KLock = KMult + 1

   !     KMXREC points to the maximum record that has been physically
   !     written, so that later records are not written before previous
   !     ones (only applies to new records).
   KMxrec = KLock + 1

   !     KBSADD is the beginning file size pointer
   !     This is the file size at the beginning of a write (KFSIZE is
   !     what the size will be after the write has been completed)
   KBsadd = KMxrec + 1

   !     KFILEW points to a flag indicating if the file has been written to
   KFilew = KBsadd + 1

   !     KREADO points to a flag indicating if the file is read only
   KReado = KFilew + 1

   !     KSUSER points to a flag indicating if the user is the super user
   !     (i.e., their password matches the file password) (0=no, 1=yes).
   KSuser = KReado + 1

   !     KEXCL indicats if the file has been exclusivly opened
   KExcl = KSuser + 1

   !     KWLOCK indicats if the file is in a write lock state
   KWlock = KExcl + 1

   !     Permanent seciton file pointers (this area stored on disk)

   !     KPERM pointes to the permanent section in IFLTAB
   KPerm = KWlock + 1

   !     KDSS points to the identifier 'ZDSS', indicating that this is
   !     a DSS file
   KDss = KPerm

   !     KNRECS points to the number of records in the file
   KNrecs = KDss + NDss

   !     KSEQNO points to the sequence number, used for the default tag
   KSeqno = KNrecs + 1

   !     KHSIZE points to the hash size code from ZFSIZE.
   KHsize = KSeqno + 1

   !     KVERS is the DSS software version for this file
   !     KVERS must always remain in the same location in the file
   !     so past and future versions can recognize the file as DSS
   KVers = KHsize + 1

   !     KFSIZE is the file size pointer (in machine words)
   KFsize = KVers + NVers

   !     KDEAD is the dead space pointer
   KDead = KFsize + 1

   !     KCREAT pointes to the date the file was created
   KCreat = KDead + 1

   !     KLWDAT points to the date the file was last written to
   KLwdat = KCreat + NDate

   !     KLWTIM points to the time the file was last written to
   KLwtim = KLwdat + NDate

   !     KTAGBK is the address of the tag-hash code block.  This block
   !     aids in finding a pathname, given its tag.
   KTagbk = KLwtim + NTime

   !     KHASH points to the maximum hash value for this file
   KHash = KTagbk + 1

   !     KTABLE indicates whether a hash table is uses (structure 1)
   !     or a hash goes directly to a pathname bin.
   KTable = KHash + 1

   !     KBNBLK points to the number of bins per block (except
   !     for the first block).
   KBnblk = KTable + 1

   !     KBNREM points to the number of bins remaining in the current block
   KBnrem = KBnblk + 1

   !     KBNSIZ points to the size of the pathname bin (in words)
   KBnsiz = KBnrem + 1

   !     KAFBIN points to the location of the first bin
   KAfbin = KBnsiz + 1

   !     KANBIN points to the location of the next empty bin
   KAnbin = KAfbin + 1

   !     KTAGS points to the record tag scheme (takes up 16 words)
   KTags = KAnbin + 1

   !     File effiency variables

   !     KBINS indicates the number of pathname bins used in the file
   KBins = KTags + 16

   !     KHUSED are the number of hash codes used.  This will always be
   !     less than or equal to KHASH
   KHused = KBins + 1

   !     KBOVER is the number of overflow bins - previous bins filled
   KBover = KHused + 1

   !     KMAXPH is the maximum number of pathnames for any one bin
   KMaxph = KBover + 1

   !     KMAXHC is the hash code for this
   KMaxhc = KMaxph + 1

   !     KCOMPI is a pointer to compression information
   KCompi = KMaxhc + 1

   !     KCOMPN is the length of this compression information
   KCompn = KCompi + 1

   !     KITSIN is the amount to increment an irregular time seris block by
   KItsin = KCompn + 1

   !     KITSDA is the minimum block size for the I.T.S. day block
   KItsda = KItsin + 1

   !     KITSMO is the minimum block size for the I.T.S. month block
   KItsmo = KItsda + 1

   !     KITSYE is the minimum block size for the I.T.S. year block
   KItsye = KItsmo + 1

   !     KITSDE is the minimum block size for the I.T.S. decade block
   KItsde = KItsye + 1

   !     KITSCE is the minimum block size for the I.T.S. century block
   KItsce = KItsde + 1

   !     KFPASS points to the file password (encoded)
   KFpass = KItsce + 1

   !     KMXPRT points to the maximum lenghts of pathname parts
   KMxprt = KFpass + NPass

   !     additional words are reserved after the perm
   !     section for any future use

   kres = KMxprt + nmxprt

   !     Set KEY2 location
   KEy2 = kres + 15

   !     Figure out NPERM
   NPerm = KEy2 - KPerm

   !     Other information in IFLTAB

   !     Last Pathname accessed Information

   !     KAINFO points to the location of the last paths info block
   KAinfo = KEy2 + 1

   !     KDTYPE points to the last paths data type (time-series, paired)
   KDtype = KAinfo + 1

   !     KPADD points to the address of the last pathname's bin
   KPadd = KDtype + 1

   !     KPJBIN points to the location in the last pathname's bin
   KPjbin = KPadd + 1

   !     KPNHEA points to the header length of the last pathname
   KPnhea = KPjbin + 1

   !     KPNDAT points to the data length of the last pathname
   KPndat = KPnhea + 1

   !     KLPFOU points to word indication if the last pathname was found
   KLpfou = KPndat + 1

   !     KINTAB points to indication if last pathname's hash was in table
   KIntab = KLpfou + 1

   !     KLPATL points to the length of the last pathname (in characters)
   KLpatl = KIntab + 1

   !     KLPATH points to the last pathname
   KLpath = KLpatl + 1

   !     Read Buffer information
   !     KRBNPA points to the number of characters in the pathname
   KRbnpa = KLpath + 79 / NCpw + 1

   !     KRBHBE points to the current header address (next set to be read)
   KRbhbe = KRbnpa + 1

   !     KBRHEN points to the ending address of the header block
   KRbhen = KRbhbe + 1

   !     KRBDBE points to the current data address (next set to be read)
   KRbdbe = KRbhen + 1

   !     KBRDEN points to the ending address of the data block
   KRbden = KRbdbe + 1

   !     KRBPAT points to the pathname for this read buffer
   KRbpat = KRbden + 1

   !     Write Buffer information
   !     KWBNPA points to the number of characters in the pathname
   KWbnpa = KRbpat + 79 / NCpw + 1

   !     KWBSIZ points to a flag if the data size has been pre-specified
   KWbsiz = KWbnpa + 1

   !     KWBHAD points to the current address of the header block
   KWbhad = KWbsiz + 1

   !     KWBDAD points to the current address of the data block
   KWbdad = KWbhad + 1

   !     KRBPAT points to the pathname for this write buffer
   KWbpat = KWbdad + 1

   KComp = KWbpat + 79 / NCpw + 1

   KEy3 = KComp + NComp

   !     Pointers for pathname bins (generally 2nd char is 'B')

   !     KBSTAT points to the status flag of the bin
   KBstat = 0

   !     KBNPAT points to the number of characters in this pathname
   KBnpat = KBstat + 1

   !     KBPATH points to the pathname
   KBpath = KBnpat + 1

   !     KBAINF points to the address of the information block
   !     The following variables are used with the length of the pathname
   !     (in words) added to them
   KBainf = KBpath

   !     KBNHEA points to the number of header words stored for this record
   KBnhea = KBainf + 1

   !     KBNDAT points to the number of data words stored for this record
   KBndat = KBnhea + 1

   !     KBLNDA points to the logical number of data (for example, the
   !     number of uncompressed data, or data without missing flags
   KBlnda = KBndat + 1

   !     KBTYPE points to the data type (e.g., time-series)
   KBtype = KBlnda + 1

   !     KBTAG points to the record tag identifier
   KBtag = KBtype + 1

   !     KBHASH points to the hash code used for this record
   KBhash = KBtag + NTag

   !     KBRES1 is a reserved area
   KBres1 = KBhash + 1

   !     Figure out the number of words for each pathname in the bin,
   !     excluding the pathname:
   !     (actual space = NLBIN + NWPATH)
   NLbin = KBres1 - KBstat + 1

   !     Data information block buffer (generally 2nd char is 'I')

   !     KIFLAG points fo a flag indicating a information block (=-9753)
   KIflag = 1

   !     KISTAT points to this records status
   KIstat = KIflag + 1

   !     KINPAT point to the number of characters in the pathname
   KInpat = KIstat + 1

   !     KIPATH points to the pathname for this record
   KIpath = KInpat + 1

   !     The following are added to the number of words in the pathname

   !     KIPASS is the record password (2 words long) (encoded)
   KIpass = KIpath

   !     KIADAT points to the data location
   KIadat = KIpass + NPass

   !     KINDAT points to the length of the data
   KIndat = KIadat + 1

   !     KILNDA points to the logical number of data (e.g., uncompressed)
   KIlnda = KIndat + 1

   !     KIVER points to the record version number (number times written)
   KIver = KIlnda + 1

   !     KIPROG points to the program which last wrote to this record
   KIprog = KIver + 1

   !     KIDATE, KITIME points to the date and time last written to
   KIdate = KIprog + NProg
   KItime = KIdate + NDate

   !     KITAG point to the record tag
   KItag = KItime + NTime

   !     KITYPE point to the data type (e.g., time-series)
   KItype = KItag + NTag

   !     KICOMP points to the data compression flag (=0 if no compression)
   KIcomp = KItype + 1

   !     KIQUAL points to the data quality flag (or alternative data flag)
   KIqual = KIcomp + 1

   !     KIAIHE points to the address of the internal header
   KIaihe = KIqual + 1

   !     KINIHE points to the length of the internal header
   KInihe = KIaihe + 1

   !     KIACHE points to the address of the compression header
   KIache = KInihe + 1

   !     KINCHE points to the length of the compression header
   KInche = KIache + 1

   !     KIAUHE points to the address of the User's header
   KIauhe = KInche + 1

   !     KINUHE points to the length of the User's header
   KInuhe = KIauhe + 1

   !     KIPREC points to the data precision (1=tenth, 2=hundredth)
   KIprec = KInuhe + 1

   !     KIRES is a reserved spot for future use.
   KIres = KIprec + 1

   !     compute the length of the information block, less the pathname
   NInfo = KIres - KIflag + 1

   !     INITILIZATION COMPLETE

   !     CALL TRKSET ( 'SUBVER2', CVERS(3:3))

   IF (MLevel >= 10) WRITE(MUnit, 99002)
   99002 FORMAT(t5, "-----DSS---ZINIT:  Exit")

END SUBROUTINE zinit
BLOCKDATA zbkdat
   USE iso_fortran_env, ONLY: INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSKZ.H'
   INCLUDE 'ZDSSLZ.H'
   INCLUDE 'ZDSSCZ.H'
   INCLUDE 'ZDSSNZ.H'
   INCLUDE 'ZDSSIZ.H'
   INCLUDE 'ZDSSMZ.H'
   INCLUDE 'ZDSSCM.H'
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   LOGICAL :: LDcdbg, LFirst
   INTEGER :: MDcunt
   COMMON /dcdbug/ LDcdbg, MDcunt
   COMMON /words / IWord
   COMMON /zdssfz/ LFirst
   !
   ! End of declarations
   !
   !  SUBROUTINE ZBKDAT

   !  Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSCM

   !  DO NOT CHANGE THE STYLE OF THE FIRST TWO CHARACTERS OF CVERS
   !  THE FIRST CHARACTER IDENTIFIES THE VERSION NUMBER (4,5,6, ETC)
   !  THE SECOND CHARACTER IDENTIFIES THE FILE AS A DSS FILE.

   DATA CVers/"6-GY    "/

   DATA MLevel/4/
   DATA MUnit/6/

   DATA LDcdbg/.FALSE./
   DATA MDcunt/6/

   DATA LFirst/.TRUE./
   DATA LRead/.FALSE./
   DATA LWrite/.FALSE./
   DATA LUndel/.FALSE./
   DATA LMap/.FALSE./
   DATA LCcdat/.FALSE./
   DATA LExcl/.FALSE./
   DATA LWlock/.FALSE./
   DATA LProtc/.FALSE./
   DATA LReado/.FALSE./
   DATA LCofil/.FALSE./
   DATA LTol/.FALSE./

   !  FIRST UNIT TO OPEN LESS ONE
   DATA NUnit/70/
   DATA NFiles/0/

   !  Default hash size
   DATA IHsize/0/

   !  Default data precision
   DATA IPrec/0/

   !  ALTERNATIVE UNIT NUMBER (LDUNIT)
   DATA LDunit/.FALSE./
   DATA IDunit/0/

   DATA CProg/"Undefi"/
   DATA CTag/" "/
   DATA CRntag/" "/
   DATA CKpath/" "/

   !  LOGICAL NUMBER OF DATA.  IF -1, USE NDATA BY DEFAULT
   DATA NLdata/ -1/

   !  132 COLUMN OUTPUT BY DEFAULT;  80 COL MUST BE SET
   DATA L80col/.FALSE./

   !  FILE SIZE PARAMETERS - SET TO DEFAULT
   DATA LSzset/.FALSE./
   DATA LStabl/.FALSE./
   DATA LTscmp/.FALSE./
   DATA LCatst/.FALSE./
   DATA LSqsta/.FALSE./

   !  Variables for INTEGER*6 on Harris
   DATA IZero/0/

   !  IWORD(1) - NCMW - NUMBER OF CHAR PER MACHINE WORD
   !  IWORD(2) - NCPW - NUMBER OF CHAR PER LOGICAL WORD
   !  IWORD(3) - NBCH - NUMBER OF BITS PER CHARACTER
   !  IWORD(4) - MASKA - CHARACTER MASK
   !  IWORD(5) - MAS - COMPLEMENT OF MASKA
   !  IWORD(6) - NBMW - NUMBER OF BITS PER MACHINE WORD
   !  IWORD(7) - NCMW - NUMBER OF CHARACTERS PER MACHINE WORD
   !  IWORD(8) - INTEGD - NUMBER OF SINGLE INTEGER WORDS IN
   !  DOUBLE INTEGER WORD
   !  IWORD(9) - IREALS - NUMBER OF SINGLE INTEGER WORDS IN
   !  SINGLE REAL WORD
   !  IWORD(10) - IREALD - NUMBER OF SINGLE INTEGER WORDS IN
   !  DOUBLE REAL WORD

   !  DATA FOR HARRIS
   !  DATA IWORD/3,6,8,'377,'77777400,24,3,2,2,4/
   !  DATA FOR CDC
   !  DATA IWORD/10,10,6,77B,77777777777777777700B,60,10,1,1,2/
   !  DATA FOR HEWLETT PACKARD 9000
   !  DATA IWORD/4,4,8,0,0,32,4,1,1,2/
   !  DATA FOR IBM-PC USING MS DOS WITH 4 BYTE WORDS
   !  Green Hills and LPI fortran has words set in subroutine BKDATW
   !  DATA IWORD/4,4,8,0,0,32,4,1,1,2/
   !  DATA FOR IBM-PC USING MS FORTRAN WITH 2 BYTE WORDS
   !  DATA IWORD/2,4,8,0,0,16,2,2,2,4/
   !  DATA FOR IBM
   !  DATA IWORD/4,4,8,ZFF,ZFFFFFF00,32,4,1,1,2/

   !  RETURN

END BLOCKDATA zbkdat
