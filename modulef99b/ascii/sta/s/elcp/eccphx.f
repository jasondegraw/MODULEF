      SUBROUTINE ECCPHX(NP,SURM,DPB,X,Y,Z,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU TABLEAU DES CONTRAINTES POUR L'ELEMENT DE PLAQUE
C  ---   TRIACPH1. COUPLAGE DE L'ELEMENT DE MEMBRANE TRIA2P3D ET DE
C        L'ELEMENT DE PLAQUE TRIACLTR
C PARAMETRES D'ENTREE:
C  NP    : NOMBRE DE POINTS DE L ELEMENT
C  X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT
C  SURM  : CAS ISOTROPE: SURM(1)=MODULE DE YOUNG
C                        SURM(2)=COEFFICIENT DE POISSON
C                        SURM(3)=EPAISSEUR
C                        SURM(4)=0 CONTRAINTES GLOBALES
C                        SURM(4)=1 CONTRAINTES LOCALES
C          CAS ANISOTROPE: PAS ENCORE PROGRAMME
C PARAMETRES RESULTATS:
C  SIGMA : TABLEAU (R.S.P.) CONTENANT LES COORDONNEES DU BARYCENTRE
C  DSIGMA: TABLEAU DES CONTRAINTES (DOUBLE PRECISION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S. FAYOLLE                INRIA    1986
C ....................................................................
      DOUBLE PRECISION X21,X31,Y21,Y31,X32,Y32,DELTA,YOUNG,POISON,
     +                 EPAISS,COEFF,SOM1,VMU,ALPHA,S,XX,YY,DPB(2,9),
     +                 TAUX(3,18),TAUX1(2,9),TAUX2(4,18),TAUX3(2,9),
     +                 DF(2,2),E(3,4),XB(3),YB(3),BX(3),BY(3),BXY(3),
     +                 DX(9),DY(9),DXY(9),T(3,3),DEP(27),AUS(27,27),
     +                 A(9,9)
      DOUBLE PRECISION SURM,DSIGMA
      DIMENSION SIGMA(*),DSIGMA(*),SURM(*),X(*),Y(*),Z(*)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,X21,Y21,X31,Y31,DELTA,
     +              SOL(30,9),X32,Y32,A,T,CSI(3),ETA1(3),NW1(550)
C
      DPB(2,9)=.22222222
      IF(INDICS) 7,7,8
    7 CALL LOCALE(X,Y,Z,T,CSI,ETA1)
      X21    = CSI(2) - CSI(1)
      Y21    = ETA1(2) - ETA1(1)
      X31    = CSI(3) - CSI(1)
      Y31    = ETA1(3) - ETA1(1)
      X32    = CSI(3) - CSI(2)
      Y32    = ETA1(3) - ETA1(2)
      DELTA  = X21*Y31 - X31*Y21
      CALL FBASE(CSI,ETA1)
      INDICS = 1
    8 CONTINUE
      IF(INDICE) 9,9,10
    9 CALL AZEROD(9,9,1,A)
C
      A(1,1)=1.D0
      A(4,4)=1.D0
      A(7,7)=1.D0
      A(2,2)=X21
      A(3,2)=X31
      A(2,3)=Y21
      A(3,3)=Y31
      A(5,5)=X32
      A(6,5)=-X21
      A(5,6)=Y32
      A(6,6)=-Y21
      A(8,8)=-X31
      A(9,8)=-A(5,5)
      A(8,9)=-Y31
      A(9,9)=-A(5,6)
      INDICE = 1
   10 YOUNG  = SURM(1)
      POISON = SURM(2)
      EPAISS = SURM(3)
      CALL AZEROD(162,1,1,DSIGMA)
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES DE MEMBRANE
C    3*6  TERMES
C
      CALL AB0D(2,9,9,DPB,A,TAUX1)
      DF(1,1)= Y31/DELTA
      DF(2,1)=-X31/DELTA
      DF(1,2)=-Y21/DELTA
      DF(2,2)= X21/DELTA
      CALL AB0D(2,2,9,DF,TAUX1,TAUX3)
      DO 12 I=1,2
        DO 11 J=1,9
          TAUX2(I,J)=TAUX3(I,J)
          TAUX2(I+2,J+9)=TAUX3(I,J)
          TAUX2(I,J+9)=0.D0
          TAUX2(I+2,J)=0.D0
   11   CONTINUE
   12 CONTINUE
      SOM1=1.D0+POISON
      VMU=YOUNG*EPAISS/(2.D0*SOM1)
      ALPHA=YOUNG*POISON*EPAISS/(1.D0-(POISON*POISON))
      E(1,1)=ALPHA+2.D0*VMU
      E(2,1)=ALPHA
      E(3,1)=0.D0
      E(1,2)=0.D0
      E(2,2)=0.D0
      E(3,2)=VMU
      E(1,3)=0.D0
      E(2,3)=0.D0
      E(3,3)=VMU
      E(1,4)=ALPHA
      E(2,4)=ALPHA+2.D0*VMU
      E(3,4)=0.D0
      CALL AB0D(3,4,18,E,TAUX2,TAUX)
C
      K1=1
      DO 13 I=1,3
      DSIGMA(K1) = TAUX(I,1)
      DSIGMA(K1+6) = TAUX(I,2)
      DSIGMA(K1+12) = TAUX(I,3)
      DSIGMA(K1+18) = TAUX(I,10)
      DSIGMA(K1+24) = TAUX(I,11)
      DSIGMA(K1+30) = TAUX(I,12)
      K1=K1+1
   13 CONTINUE
      K1=55
      DO 14 I=1,3
      DSIGMA(K1) = TAUX(I,4)
      DSIGMA(K1+6) = TAUX(I,5)
      DSIGMA(K1+12) = TAUX(I,6)
      DSIGMA(K1+18) = TAUX(I,13)
      DSIGMA(K1+24) = TAUX(I,14)
      DSIGMA(K1+30) = TAUX(I,15)
      K1=K1+1
   14 CONTINUE
      K1=109
      DO 15 I=1,3
      DSIGMA(K1) = TAUX(I,7)
      DSIGMA(K1+6) = TAUX(I,8)
      DSIGMA(K1+12) = TAUX(I,9)
      DSIGMA(K1+18) = TAUX(I,16)
      DSIGMA(K1+24) = TAUX(I,17)
      DSIGMA(K1+30) = TAUX(I,18)
      K1=K1+1
   15 CONTINUE
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES DE FLEXION
C    3*9  TERMES
C
      ALPHA=YOUNG*EPAISS*EPAISS*EPAISS/(12.D0*(1.D0-POISON*POISON))
      XX=(CSI(1)+CSI(2)+CSI(3))/3.
      YY=(ETA1(1)+ETA1(2)+ETA1(3))/3.
      XB(1)=(CSI(2)+CSI(3)+XX)/3.
      YB(1)=(ETA1(2)+ETA1(3)+YY)/3.
      XB(2)=(CSI(1)+CSI(3)+XX)/3.
      YB(2)=(ETA1(1)+ETA1(3)+YY)/3.
      XB(3)=(CSI(1)+CSI(2)+XX)/3.
      YB(3)=(ETA1(1)+ETA1(2)+YY)/3.
      DO 17 J=1,9
        L=0
        DO 16 K=1,3
          BX(K)=2.*SOL(4+L,J)+6.*SOL(7+L,J)*XB(K)+2.*SOL(9+L,J)*YB(K)
          BY(K)=2.*SOL(6+L,J)+2.*SOL(10+L,J)*XB(K)+6.*SOL(8+L,J)*YB(K)
          BXY(K)=SOL(5+L,J)+2.*SOL(9+L,J)*XB(K)+2.*SOL(10+L,J)*YB(K)
          L=L+10
   16   CONTINUE
        DX(J)=(BX(1)+BX(2)+BX(3))/3.
        DY(J)=(BY(1)+BY(2)+BY(3))/3.
        DXY(J)=(BXY(1)+BXY(2)+BXY(3))/3.
   17 CONTINUE
      K = 40
      DO 18 J=1,3
        DSIGMA(K)=-ALPHA*(DX(J)+POISON*DY(J))
        DSIGMA(K+1)=-ALPHA*(POISON*DX(J)+DY(J))
        DSIGMA(K+2)=ALPHA*(1.D0-POISON)*DXY(J)
        K=K+6
   18 CONTINUE
      K = 94
      DO 19 J=1,3
        DSIGMA(K)=-ALPHA*(DX(J+3)+POISON*DY(J+3))
        DSIGMA(K+1)=-ALPHA*(POISON*DX(J+3)+DY(J+3))
        DSIGMA(K+2)=ALPHA*(1.D0-POISON)*DXY(J+3)
        K=K+6
   19 CONTINUE
      K = 148
      DO 20 J=1,3
        DSIGMA(K)=-ALPHA*(DX(J+6)+POISON*DY(J+6))
        DSIGMA(K+1)=-ALPHA*(POISON*DX(J+6)+DY(J+6))
        DSIGMA(K+2)=ALPHA*(1.D0-POISON)*DXY(J+6)
        K=K+6
   20 CONTINUE
C
C  LE TABLEAU DES CONTRAINTES EST DE TAILLE 6*18
C
C   COORDONNEES DU POINT DE CALCUL
C
      SIGMA(1)=(X(1)+X(2)+X(3))/3.
      SIGMA(2)=(Y(1)+Y(2)+Y(3))/3.
      SIGMA(3)=(Z(1)+Z(2)+Z(3))/3.
      SIGMA(4)=0.
C
C  CHANGEMENT DE REPERE  LOCAL -> GLOBAL
C
      IF(SURM(4) .EQ. 1) GO TO 26
      CALL AZEROD(27,27,1,AUS)
      K=0
      DO 21 I=1,3
        AUS(K+1,K+1)=T(1,1)
        AUS(K+1,K+4)=T(1,2)
        AUS(K+1,K+7)=T(1,3)
        AUS(K+2,K+2)=T(1,1)
        AUS(K+2,K+3)=T(1,2)
        AUS(K+3,K+2)=T(2,1)
        AUS(K+3,K+3)=T(2,2)
        AUS(K+4,K+1)=T(2,1)
        AUS(K+4,K+4)=T(2,2)
        AUS(K+4,K+7)=T(2,3)
        AUS(K+5,K+5)=T(1,1)
        AUS(K+5,K+6)=T(1,2)
        AUS(K+6,K+5)=T(2,1)
        AUS(K+6,K+6)=T(2,2)
        AUS(K+7,K+1)=T(3,1)
        AUS(K+7,K+4)=T(3,2)
        AUS(K+7,K+7)=T(3,3)
        AUS(K+8,K+8)=T(1,1)
        AUS(K+8,K+9)=T(1,2)
        AUS(K+9,K+8)=T(2,1)
        AUS(K+9,K+9)=T(2,2)
        K=K+9
   21 CONTINUE
      DO 25 J=1,6
        KK=J
        DO 23 I=1,27
          S=0.D0
          DO 22 K=1,27
            S=S+AUS(K,I)*DSIGMA(KK)
            KK=KK+6
   22     CONTINUE
          DEP(I)=S
          KK=J
   23   CONTINUE
        KK=J
        DO 24 K=1,27
          DSIGMA(KK)=DEP(K)
          KK=KK+6
   24   CONTINUE
   25 CONTINUE
C
C DECALAGE DE 14 MOTS  EFFECTUE PAR ADRESSAGE DE AE A L'APPEL
C
   26 CONTINUE
      END
