      SUBROUTINE CALCOE(NTY,MUA4,NTDL,AMUA5,DMUA5,LMUA5,GLOB,
     &               DGLOB,IGLOB,COEF,DCOEF,NOEFI,IFRON)
C .....................................................................
C     PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DOUBLE PRECISION DMUA5,DGLOB,DCOEF
      DIMENSION MUA4(0:NTDL),AMUA5(LMUA5),DMUA5(LMUA5),GLOB(IGLOB),
     &        DGLOB(IGLOB),COEF(NOEFI,2),DCOEF(NOEFI,2),IFRON(NOEFI,2)
      IF( NTY .EQ. 2) THEN
         DO 1 I = 1,NOEFI
            NLOC        = IFRON(I,1)
            NGLOB       = IFRON(I,2)
            COEF(I,2)   = AMUA5(MUA4(NLOC))
            GLOB(NGLOB) = GLOB(NGLOB)+COEF(I,2)
   1     CONTINUE
      ELSE
         DO 2 I = 1,NOEFI
            NLOC         = IFRON(I,1)
            NGLOB        = IFRON(I,2)
            DCOEF(I,2)   = DMUA5(MUA4(NLOC))
            DGLOB(NGLOB) = DGLOB(NGLOB)+DCOEF(I,2)
   2     CONTINUE
      END IF
      END
