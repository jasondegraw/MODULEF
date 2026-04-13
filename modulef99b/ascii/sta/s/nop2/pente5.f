      SUBROUTINE PENTE5(I,J,COORD,D,ANGV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ON CALCULE LA LONGUEUR D(I) DU VECTEUR (I,J) ET L'ANGLE ANGV(I)
C  QU'IL FAIT AVEC L'AXE X
C  ...................................................................
      DIMENSION COORD(*),D(*),ANGV(*)
      DOUBLE PRECISION PI,DPI,Z5PI,TPIS2
      DATA PI,DPI,Z5PI,TPIS2/3.1415926535897932,6.2831853071795864,
     +                       1.5707963267948966,4.7123889803846898/
C
      K = 2 * J
      L = 2 * I
      XX   = COORD(K-1) - COORD(L-1)
      YY   = COORD(K)   - COORD(L)
      D(I) = SQRT( XX*XX + YY*YY )
      IF ( XX .EQ. 0. ) THEN
         IF ( YY .GT. 0. ) THEN
            ANGV(I) = Z5PI
                           ELSE
            ANGV(I) = TPIS2
         END IF
                        ELSE
         TETA = ATAN( YY/XX )
         IF ( XX .LT. 0. ) TETA =TETA + PI
         IF ( TETA .LT. 0. ) TETA = TETA + DPI
         ANGV(I) = TETA
      END IF
      END
