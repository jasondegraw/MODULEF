      SUBROUTINE VP2TRI(B1,B2,C1,EPS,DLAM,VPROP)
C ...................................................................
C     BUT : CALCUL DES VALEURS PROPRES D'UNE MATRICE 2.2
C     ---   SYMETRIQUE  PAR UNE METHODE DIRECTE
C -------------------------------------------------------------------
C     ENTREES : B1,B2,C1 COEFFICIENTS DE LA MATRICE
C     SORTIES : DLAM(2) VALEURS PROPRES EN ORDRE CROISSANT
C               VPROP(2,2) VECTEURS PROPRES
C -------------------------------------------------------------------
      DOUBLE PRECISION B1,B2,C1,DLAM,VPROP,S,D1,D2,DELTA,EPS
      DIMENSION DLAM(2),VPROP(2,2)
C     ---------------------------------------
C     --- 1 CAS: TERME NONDIAGONAL NONNUL ---
C     ---------------------------------------
      IF(ABS(C1) .GT. EPS) THEN
         DELTA = SQRT((B1-B2)**2*.25D0+C1**2)
         S = (B1+B2)*.5
         IF(S .GE. 0.) THEN
            DLAM(2) = S+DELTA
            DLAM(1) = (B1*B2-C1**2)/DLAM(2)
         ELSE
            DLAM(1) = S-DELTA
            DLAM(2) = (B1*B2-C1**2)/DLAM(1)
         END IF
C
C        CALCUL DES VECTEURS PROPRES
         DO 1 I = 1,2
            D1         = C1/(DLAM(I)-B1)
            VPROP(2,I) = 1.D0/SQRT(1.D0+D1**2)
            VPROP(1,I) = D1*VPROP(2,I)
    1    CONTINUE
C     --------------------------------------
C     ---  CAS 2 : TERME NONDIAGONAL NUL ---
C     --------------------------------------
      ELSE
         IF (B2 .GE. B1) THEN
            DLAM(1)    = B1
            VPROP(1,1) = 1.D0
            VPROP(2,1) = 0.
            DLAM(2)    = B2
            VPROP(1,2) = 0.
            VPROP(2,2) = 1.D0
         ELSE
            DLAM(1)    = B2
            VPROP(1,1) = 0.
            VPROP(2,1) = 1.D0
            DLAM(2)    = B1
            VPROP(1,2) = 1.D0
            VPROP(2,2) = 0.D0
         END IF
      END IF
      END
