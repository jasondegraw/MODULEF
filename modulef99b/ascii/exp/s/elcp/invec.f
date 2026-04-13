      SUBROUTINE INVEC(J,N)
C ==================================================================
C     INITIALISATION D'UN VECTEUR ENTIER A ZERO: J <---- 0
C $
C ==================================================================
      INTEGER   N,J(*)
      DO 10 I=1,N
        J(I)=0
 10   CONTINUE
      END
