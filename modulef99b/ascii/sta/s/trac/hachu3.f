      SUBROUTINE HACHU3(C1,C2,DIREC,PAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DE HACHURES DANS UN TRIANGLE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  DIREC  : ANGLE EN RADIANS PAR RAPPORT A L'HORIZONTALE
C  PAS    : ESPACE ENTRE DEUX HACHURES
C  C1(3)  : ABSCISSES DES SOMMETS DU TRIANGLE (SENS TRIGO)
C  C2(3)  : ORDONNEES DES SOMMETS DU TRIANGLE (SENS TRIGO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  :  J.F. BOURGAT   PL. GEORGE F. PISTRE     INRIA 1987
C  ....................................................................
      DIMENSION C1(*),C2(*)
      DIMENSION IP1(3),A(3),B(3),C(3),AA(3),MMG(3),MMD(3),MG(3),MD(3),
     +          XX(2),YY(2)
C      KGROS  = 1      OPTIM
      INDIC  = 1
      PI     = 3.14159
      IP1(1) = 2
      IP1(2) = 3
      IP1(3) = 1
      SINDI  = SIN(DIREC)
      COSDI  = COS(DIREC)
      DO 10 I=1,3
         I1    = IP1(I)
         A(I)  = C2(I ) - C2(I1)
         B(I)  = C1(I1) - C1(I)
         C(I)  = C1(I)*C2(I1) - C2(I)*C1(I1)
         AA(I) = B(I)*SINDI + A(I)*COSDI
         SEG   = SQRT(A(I)*A(I) + B(I)*B(I))
         EPS   = 0.001*SEG
         ANGLE = ATAN2(C2(I1)-C2(I),C1(I1)-C1(I))
         IF (ABS(SIN(ANGLE-DIREC)) .LT. 0.001) GO TO 9
         IF (ABS(B(I)) .LT. EPS) GO TO 5
         XI1 = (AA(I)*C1(I ) + C(I)*COSDI) / (B(I)*PAS)
         XI2 = (AA(I)*C1(I1) + C(I)*COSDI) / (B(I)*PAS)
         GO TO 6
    5    XI1    = -(A(I)*COSDI*C2(I ) + C(I)*SINDI) / (A(I)*PAS)
         XI2    = -(A(I)*COSDI*C2(I1) + C(I)*SINDI) / (A(I)*PAS)
    6    XG     = MIN(XI1,XI2)
         XD     = MAX(XI1,XI2)
         MMG(I) = INT(XG)
         MMD(I) = INT(XD)
         IF (XG .GT. 0.) MMG(I) = MMG(I) + 1
         IF (XD .LT. 0.) MMD(I) = MMD(I) - 1
         GO TO 10
    9    MMG(I) = 1
         MMD(I) = 0
   10 CONTINUE
      DO 20 I=1,3
         I2    = IP1(IP1(I))
         MG(I) = MAX(MMG(I),MMG(I2))
         MD(I) = MIN(MMD(I),MMD(I2))
   20 CONTINUE
      DO 30 I=1,3
         I1 = IP1(I)
         I2 = IP1(I1)
         IF (MD(I) .LT. MG(I)) GO TO 30
         ANGLE1 = ATAN2(SINDI,COSDI)
         ANGLE2 = ATAN2(C2(I1)-C2(I),C1(I1)-C1(I))
         ANGLE  = ANGLE2 - ANGLE1
         IF (ANGLE .LT. 0.) ANGLE = ANGLE + 2.*PI
         II = I
         IF (ANGLE .GT. PI) GO TO 31
         III = I2
         I2  = II
         II  = III
   31    M1  = MG(I)
         M2  = MD(I)
         DO 32 M=M1,M2
            XX(1) = (-C(II)*COSDI + M*B(II)*PAS) / AA(II)
            YY(1) = -(C(II)*SINDI + M*A(II)*PAS) / AA(II)
            XX(2) = (-C(I2)*COSDI + M*B(I2)*PAS) / AA(I2)
            YY(2) = -(C(I2)*SINDI + M*A(I2)*PAS) / AA(I2)
            INDIC = -INDIC
            IF (INDIC .LT. 0) GO TO 33
            CALL POLY2(XX,YY,2)
            GO TO 32
   33       CONTINUE
            XX(2) = (-C(II)*COSDI + M*B(II)*PAS) / AA(II)
            YY(2) = -(C(II)*SINDI + M*A(II)*PAS) / AA(II)
            XX(1) = (-C(I2)*COSDI + M*B(I2)*PAS) / AA(I2)
            YY(1) = -(C(I2)*SINDI + M*A(I2)*PAS) / AA(I2)
            CALL POLY2(XX,YY,2)
   32    CONTINUE
   30 CONTINUE
      END
