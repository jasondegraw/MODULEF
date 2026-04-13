      SUBROUTINE EM2P2X(NOTEL,X,Y,SUR,LSUR,NDSDE,AE,LVECT,XAR,YAR,
     +                  DELTA,XX,YY)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  .INRIA.
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      REAL X(LVECT,*),Y(LVECT,*),XX,YY
      DOUBLE PRECISION SUR(LVECT),AE(LVECT,*),XAR,YAR,DELTA,C60,
     +          C90,C245,C360,C445
      INTEGER NOTEL(LVECT,*),IC360(6),IC90(6),IC245(6),IP(3)
      DIMENSION XAR(LVECT,3),YAR(LVECT,3),DELTA(LVECT),XX(LVECT),
     +       YY(LVECT)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,MWW(1020)
C
      DATA IC360 /  4,  8, 11, 13, 17, 19/
      DATA IC90  / 37, 58, 26, 47, 70, 34/
      DATA IC245 / 43, 53, 62, 64, 74, 76/
      DATA IP    / 2, 3, 1/
C
      IF (INDICS .NE. 1) THEN
         DO 1 I = 1, 3
            DO 1 LV = 1, LVECT
               XAR (LV,I) = DBLE(X(LV,IP(I))) - DBLE(X(LV,I)) 
               YAR (LV,I) = DBLE(Y(LV,IP(I))) - DBLE(Y(LV,I))
    1    CONTINUE
         DO 3 LV = 1, LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3) 
 3       CONTINUE 
         INDICS = 1
      ENDIF
C
      IF ( IABS(NOTEL(1,1)) .GE. 20 ) THEN 
         DO 12 LV = 1, LVECT
            XX(LV) =  ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
            YY(LV) =  ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
   12       CONTINUE
         NCOMP = 1
         LONG  = 1
         NPI = 1
         CALL SPUVEL('ROTC',NDSDE,XX,YY,N,LONG,NCOMP,LVECT,SUR,NPI)
      ENDIF
C
C    -----   CALCUL DE AE(.)  -----
C
      DO 5 J=1,78
      DO 5 LV=1,LVECT
         AE(LV,J) = 0.D+00
    5 CONTINUE

      K1 = 0
      K2 = 21
      DO 6 J=1,6
         K1 = K1 + J
         K2 = K2 + J + 6
         DO 10 LV = 1,LVECT
C   COEFFICIENTS DIAGONAUX
            AE(LV,K1) = SUR(LV)*DELTA(LV) / 60.D+00
            AE(LV,K2) = SUR(LV)*DELTA(LV) * 4.D+00 / 45.D+00
C   COEFFICIENTS  PRODUITS ENTRE SOMMETS
            AE(LV,IC360(J)) = -SUR(LV)*DELTA(LV) / 360.D+00
C   COEFFICIENTS  PRODUITS ENTRE SOMMETS ET MILIEUX
            AE(LV,IC90(J)) = -SUR(LV)*DELTA(LV) / 90.D+00
C   COEFFICIENTS  PRODUITS ENTRE  MILIEUX
            AE(LV,IC245(J)) = SUR(LV)*DELTA(LV) * 2.D+00 / 45.D+00
 10         CONTINUE
    6 CONTINUE
C
      END
