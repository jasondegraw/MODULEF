      SUBROUTINE DPROV(NOEFI,IFRON,COEF,IGLOB,PR,NTDL,PHI)
C .....................................................................
      DOUBLE PRECISION COEF,PHI,PR
      DIMENSION IFRON(NOEFI,2),COEF(NOEFI),PHI(NTDL),PR(IGLOB)
CDIR$ IVDEP
      DO 1 I = 1,NOEFI
        PR(IFRON(I,2)) = COEF(I)*PHI(IFRON(I,1))
 1    CONTINUE
      END
