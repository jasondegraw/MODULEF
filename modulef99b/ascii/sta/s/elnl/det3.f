      DOUBLE PRECISION FUNCTION DET3(IEAXI,NDIM,C)
C
C      CALCUL LE DETERMINANT DE LA MATRICE C
C
      DIMENSION C(9)
      DOUBLE PRECISION C
      IF (NDIM.EQ.3) THEN
         IF (IEAXI.EQ.1) THEN
            DET3=C(1)*C(5)*C(9)-C(9)*C(4)*C(2)
         ELSE
      DET3=C(1)*C(5)*C(9)+C(2)*C(6)*C(7)+C(3)*C(4)*C(8)-C(3)*C(5)*C(7)
      DET3=DET3-C(8)*C(6)*C(1)-C(9)*C(4)*C(2)
         ENDIF
C
      ELSE
          DET3=C(1)*C(4)-C(3)*C(2)
      ENDIF
      RETURN
      END
