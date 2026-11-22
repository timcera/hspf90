!

!     common block to store table label values

!     + + + PARAMETERS + + +
INTEGER :: tabmx
PARAMETER(tabmx=30)

COMMON/ctblbd/tabcnt, tabid, tabdim, pdatvl
INTEGER :: tabcnt, tabid(tabmx), tabdim(tabmx), pdatvl(tabmx)

COMMON/ctblbc/tabnam
CHARACTER(LEN=1) :: tabnam(16, tabmx)

SAVE/ctblbd/, /ctblbc/
