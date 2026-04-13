      SUBROUTINE INILD(NOEFI,IFRON,X,IGLOB,XLV,NTDL,B)
C .....................................................................
      DOUBLE PRECISION XLV,X,B
      DIMENSION XLV(IGLOB),IFRON(NOEFI,2),X(NOEFI),B(NTDL)
CDIR$ IVDEP
      DO 1 I = 1,NOEFI
         XLV(IFRON(I,2)) = X(I) - B(IFRON(I,1))
 1    CONTINUE
      END
