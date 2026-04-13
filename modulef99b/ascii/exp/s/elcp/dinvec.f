      SUBROUTINE DINVEC(V,N)
C ==================================================================
C     INITIALISATION D'UN VECTEUR REEL A ZERO: V <---- 0
C $
C ==================================================================
      INTEGER   N
      DOUBLE PRECISION V(*)
C     ------------------------
      DO 10 I=1,N
        V(I)=0.D0
 10   CONTINUE
      END
