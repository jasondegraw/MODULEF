      SUBROUTINE KALANG(COOR,SIMP,ANG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES ANGLES DU TRIANGLE DE SOMMETS SIMP
C  ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.L. GEORGE INRIA  1991
C .....................................................................
      INTEGER SIMP(3)
      REAL COOR(2,*),ANG(3)
      REAL U(2),V(2),W(2),SCAL1,SCAL2,NORM1,NORM2,NORM3,PI
C
      PI     = 3.141593
C
      DO 1 K=1,2
          U(K) = COOR(K,SIMP(2)) - COOR(K,SIMP(1))
          V(K) = COOR(K,SIMP(3)) - COOR(K,SIMP(2))
          W(K) = COOR(K,SIMP(3)) - COOR(K,SIMP(1))
    1    CONTINUE
C
      SCAL1 =  U(1)*W(1) + U(2)*W(2)
      SCAL2 = -U(1)*V(1) - U(2)*V(2)
C
      NORM1 = SQRT(U(1)**2 + U(2)**2)
      NORM2 = SQRT(V(1)**2 + V(2)**2)
      NORM3 = SQRT(W(1)**2 + W(2)**2)
C
      ANG(1) = ACOS(SCAL1/(NORM1*NORM3))
      ANG(2) = ACOS(SCAL2/(NORM1*NORM2))
      ANG(3) = PI - ANG(1) - ANG(2)
      END
