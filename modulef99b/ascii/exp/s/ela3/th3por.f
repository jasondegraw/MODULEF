      SUBROUTINE TH3POR(X,Y,Z,PT3X,PT3Y,PT3Z)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  AFFECTATION DU COMMON THELA0 DE L ELEMENT :
C  ---    SEGM 3POR
C  PARAMETRES :
C  ----------
C        - EN ENTREE :      - X,Y,Z : EXTREMITES DE L ELEMENT
C                           - PT3   : PERMET DE DEFINIR LA DIRECTION
C  'Y' LIEE AU REPERE NATUREL . LES 2 EXTREMITES ET PT3 DEFINISSENT
C  UN PLAN CONTENANT CETTE DIRECTION .
C  LA DIRECTION 'X' EST PORTEE PAR L AXE . 'Y' EST PERPENDICULAIRE
C  AUX 2 DIRECTIONS PRECEDENTES .
C       - EN SORTIE : (DANS THELA0)
C                           -    LONGUEUR DE LA POUTRE
C                           -    MATRICES DE CHANGEMENT DE BASE
C  POUR L ENSEMBLE DES DEGRES DE LIBERTES DE L ELEMENT .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : C. COMPE  INRIA AOUT 1986
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION XX1,YY1,ZZ1,XX2,YY2,ZZ2,EPS,VARL(3),
     + VAR2(3),VAR,LAMBDA(3,3),PT3X,PT3Y,PT3Z,AL2,PRS,AL,
     + C2S2H2(6,3),HS(3,3),MC(3,3)
      COMMON/THELA0/I,INDICS,K,L,C2S2H2,HS,AL,AL2,LAMBDA,MC,NWW(926)
C
      XX1 = DBLE(X(2))-DBLE(X(1))
      YY1 = DBLE(Y(2))-DBLE(Y(1))
      ZZ1 = DBLE(Z(2))-DBLE(Z(1))
      XX2 = PT3X-DBLE(X(1))
      YY2 = PT3Y-DBLE(Y(1))
      ZZ2 = PT3Z-DBLE(Z(1))
      EPS = 1.D-03
      AL2 = XX1*XX1 + YY1*YY1 + ZZ1*ZZ1
      AL  = DSQRT(AL2)
      VARL(1) = AL
      VAR2(1) = AL2
C DIRECTION 'X' -------------------------------------
      LAMBDA(1,1) = XX1
      LAMBDA(1,2) = YY1
      LAMBDA(1,3) = ZZ1
C DIRECTION 'Y' -------------------------------------
      PRS = (XX1*XX2+YY1*YY2+ZZ1*ZZ2)
      IF (DABS(PRS).LT.EPS) THEN
      LAMBDA(2,1) = XX2
      LAMBDA(2,2) = YY2
      LAMBDA(2,3) = ZZ2
      VAR2(2)     = XX2*XX2 +YY2*YY2+ZZ2*ZZ2
      VARL(2)     = DSQRT(VAR2(2))
      ELSE
      VAR = -AL2/PRS
      LAMBDA(2,1) = XX1 +  VAR*XX2
      LAMBDA(2,2) = YY1 +  VAR*YY2
      LAMBDA(2,3) = ZZ1 +  VAR*ZZ2
      VAR = XX2*XX2 +YY2*YY2 +ZZ2*ZZ2
      VAR = (VAR*AL2)/(PRS*PRS)
      VAR = VAR - 1.D00
      VAR2(2) = VAR*AL2
      VARL(2) = DSQRT(VAR2(2))
      END IF
C DIRECTION 'Z' -------------------------------------
      LAMBDA(3,1) = LAMBDA(1,2)*LAMBDA(2,3)-LAMBDA(1,3)*LAMBDA(2,2)
      LAMBDA(3,2) = LAMBDA(1,3)*LAMBDA(2,1)-LAMBDA(1,1)*LAMBDA(2,3)
      LAMBDA(3,3) = LAMBDA(1,1)*LAMBDA(2,2)-LAMBDA(1,2)*LAMBDA(2,1)
      VAR2(3)     = VAR2(2)*VAR2(1)
      VARL(3)      = AL*VARL(2)
C
      DO 10 I1=1,3
        C2S2H2(1,I1) = LAMBDA(I1,1)*LAMBDA(I1,1)/VAR2(I1)
        C2S2H2(2,I1) = LAMBDA(I1,1)*LAMBDA(I1,2)/VAR2(I1)
        C2S2H2(3,I1) = LAMBDA(I1,2)*LAMBDA(I1,2)/VAR2(I1)
        C2S2H2(4,I1) = LAMBDA(I1,1)*LAMBDA(I1,3)/VAR2(I1)
        C2S2H2(5,I1) = LAMBDA(I1,2)*LAMBDA(I1,3)/VAR2(I1)
        C2S2H2(6,I1) = LAMBDA(I1,3)*LAMBDA(I1,3)/VAR2(I1)
   10 CONTINUE
C
      EPS = 1.D-6
      DO 11 I2=1,3
        DO 12 I1=1,6
          IF (DABS(C2S2H2(I1,I2)).LT.EPS) C2S2H2(I1,I2)=0.D00
   12   CONTINUE
   11 CONTINUE
C
      DO 20 I1=1,3
        DO 21 I2=1,3
         HS(I1,I2) = LAMBDA(2,I1)*LAMBDA(3,I2)/(VARL(2)*VARL(3))
         IF (DABS(HS(I1,I2)).LT.EPS) HS(I1,I2) = 0.D00
   21   CONTINUE
   20 CONTINUE
C
      EPS = 1.D-3
      DO 30 I1=1,3
        DO 31 I2=1,3
          LAMBDA(I1,I2) = LAMBDA(I1,I2)/VARL(I1)
          IF(DABS(LAMBDA(I1,I2)).LT.EPS) LAMBDA(I1,I2) = 0.D00
   31   CONTINUE
   30 CONTINUE
      MC(1,1) = 0.D00
      MC(2,2) = 0.D00
      MC(3,3) = 0.D00
      MC(1,2) = - LAMBDA(1,3)
      MC(1,3) = LAMBDA(1,2)
      MC(2,1) = LAMBDA(1,3)
      MC(2,3) = -LAMBDA(1,1)
      MC(3,1) = -LAMBDA(1,2)
      MC(3,2) = LAMBDA(1,1)
      END
