      SUBROUTINE CALFIN(NTY,GLOB,DGLOB,IGLOB,COEF,DCOEF,LFRON,
     &               IFRON,NFRO,NDSD,vtg )
C .....................................................................
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DOUBLE PRECISION DGLOB,DCOEF
      DIMENSION GLOB(IGLOB),
     &        DGLOB(IGLOB),COEF(2*LFRON),DCOEF(2*LFRON),IFRON(2*LFRON),
     &           NFRO(0:NDSD)
      DO 10 NDS = 1,NDSD
        NOEFI = NFRO(NDS)-NFRO(NDS-1)
        IADE  = NFRO(NDS-1)+NFRO(NDS)
        IADC  = 2*NFRO(NDS-1)
        IF( NTY .EQ. 2) THEN
          DO 1 I = 1,NOEFI
            NGLOB            = IFRON(IADE+I)
            COEF(IADC+I)     = COEF(IADE+I)/GLOB(NGLOB)
            coef(iade+i)     = COEF(IADE+I)*vtg
   1      CONTINUE
        ELSE
          DO 2 I = 1,NOEFI
            NGLOB             = IFRON(IADE+I)
            DCOEF(IADC+I)     = DCOEF(IADE+I)/DGLOB(NGLOB)
            dcoef(iade+i)     = dCOEF(IADE+I)*vtg
   2      CONTINUE
        END IF
  10   CONTINUE
       END
