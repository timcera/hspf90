!     include file CIRRIG.INC - common block to store irrigation
!     data

COMMON/cirrig/irrwfg, irvadd, irmadd, irwadd, irdadd, irsadd, irosv
INTEGER :: irrwfg, irvadd, irmadd, irwadd, irdadd, irsadd, irosv(500)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(irosv, irosvr), (irosv, irosvd)
REAL :: irosvr(500)
REAL(KIND=REAL64) :: irosvd(250)

!     IRRWFG - flag indicating whether irrigation withdrawals
!              from any RCHRES are being made
!     IRVADD - address in RCHRES OSV for VOL
!     IRMADD - address in RCHRES OSV for IRMINV
!     IRWADD - address in RCHRES OSV for IRRWDL
!     IRDADD - address in RCHRES OSV for RIRDEM
!     IRSADD - address in RCHRES OSV for RIRSHT
!     IROSV  - workspace for OSV chunks
!     IROSVR - real version of workspace
!     IROSVD - double precision version of workspace
