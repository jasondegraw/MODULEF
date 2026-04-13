      SUBROUTINE VECVEC(V1,V2,N)
C ==================================================================
C     COPIE D'UN VECTEUR REEL : V2 <---- V1
C     AUTEUR : G. RIO - GUIDELC 
C ==================================================================
      INTEGER    N
      DOUBLE PRECISION V1(*),V2(*)
C     ------------------------
      DO 10 I=1,N
        V2(I)=V1(I)
 10   CONTINUE
      END
