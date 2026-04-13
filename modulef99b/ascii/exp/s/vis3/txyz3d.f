      SUBROUTINE TXYZ3D
C ************************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      COMMON/ZAXYZ/NBAX,IP1(10),IP2(10),VAL1(10),VAL2(10),IEC(10),
     +IREF(10),MODG(10),NGRAD(10),NSUB(10),XINT(10),NF(10),XHX(10),
     +XHY(10),XTIR(10),XEP(10),KL(10),KLEG(10,15),IPLA(10),
     +DIREC(10,3)
      COMMON/BOITE/XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX
      COMMON/BOITET/X1,X2,Y1,Y2,Z1,Z2
      COMMON/ZDEFAX/RDON(7),IDON(6)
      COMMON/ZLEGEN/IL,LEG(15),IPL
      DIMENSION P1(3),P2(3),XT(3)
      REAL XXF, XLONG, XLONGA
      IF(NBAX.LE.0) RETURN
       XXF = 1.
C
C CALCUL DU PLUS GRAND AXE POUR POUVOIR NORMALISER LES ECRITURES 
C  ET TIRETS DE GRADUATIONS PAR RAPPORT A CELUI-CI
      XLONG = 0.
      DO 91 I=1,NBAX
      K1=IP1(I)
      V1=VAL1(I)
      IF( K1.EQ.1) THEN 
        P1(1)=X1
        P1(2)=Y1
        P1(3)=Z1
      ELSEIF(K1.EQ.2) THEN
        P1(1)=X2
        P1(2)=Y1
        P1(3)=Z1
      ELSEIF(K1.EQ.3) THEN
        P1(1)=X2
        P1(2)=Y2
        P1(3)=Z1
      ELSEIF(K1.EQ.4) THEN
        P1(1)=X1
        P1(2)=Y2
        P1(3)=Z1
      ELSEIF(K1.EQ.5) THEN
        P1(1)=X1
        P1(2)=Y1
        P1(3)=Z2
      ELSEIF(K1.EQ.6) THEN
        P1(1)=X2
        P1(2)=Y1
        P1(3)=Z2
      ELSEIF(K1.EQ.7) THEN
        P1(1)=X2
        P1(2)=Y2
        P1(3)=Z2
      ELSEIF(K1.EQ.8) THEN
        P1(1)=X1
        P1(2)=Y2
        P1(3)=Z2
      ENDIF
C
      V2=VAL2(I)
      K2=IP2(I)
      IF( K2.EQ.1) THEN 
        P2(1)=X1
        P2(2)=Y1
        P2(3)=Z1
      ELSEIF( K2.EQ.2) THEN 
        P2(1)=X2
        P2(2)=Y1
        P2(3)=Z1
      ELSEIF( K2.EQ.3) THEN 
        P2(1)=X2
        P2(2)=Y2
        P2(3)=Z1
      ELSEIF( K2.EQ.4) THEN 
        P2(1)=X1
        P2(2)=Y2
        P2(3)=Z1
      ELSEIF( K2.EQ.5) THEN 
        P2(1)=X1
        P2(2)=Y1
        P2(3)=Z2
      ELSEIF( K2.EQ.6) THEN 
        P2(1)=X2
        P2(2)=Y1
        P2(3)=Z2
      ELSEIF( K2.EQ.7) THEN 
        P2(1)=X2
        P2(2)=Y2
        P2(3)=Z2
      ELSEIF( K2.EQ.8) THEN 
        P2(1)=X1
        P2(2)=Y2
        P2(3)=Z2
      ENDIF
      XLONGA = 0.
      DO JJ =1,3
       XLONGA = XLONGA + (P2(JJ) -P1(JJ) )**2
      ENDDO
      XLONGA = SQRT(XLONGA)
      XLONG = MAX(XLONG,XLONGA)
C
91      CONTINUE
      
C---------------------------------------------------------
CCCCCCCC
      DO 1 I=1,NBAX
      K1=IP1(I)
      V1=VAL1(I)
      GOTO (11,12,13,14,15,16,17,18),K1
   11 P1(1)=X1
      P1(2)=Y1
      P1(3)=Z1
      GOTO 20
   12 P1(1)=X2
      P1(2)=Y1
      P1(3)=Z1
      GOTO 20
   13 P1(1)=X2
      P1(2)=Y2
      P1(3)=Z1
      GOTO 20
   14 P1(1)=X1
      P1(2)=Y2
      P1(3)=Z1
      GOTO 20
   15 P1(1)=X1
      P1(2)=Y1
      P1(3)=Z2
      GOTO 20
   16 P1(1)=X2
      P1(2)=Y1
      P1(3)=Z2
      GOTO 20
   17 P1(1)=X2
      P1(2)=Y2
      P1(3)=Z2
      GOTO 20
   18 P1(1)=X1
      P1(2)=Y2
      P1(3)=Z2
   20 CONTINUE
C
      V2=VAL2(I)
      K2=IP2(I)
      GOTO (21,22,23,24,25,26,27,28),K2
   21 P2(1)=X1
      P2(2)=Y1
      P2(3)=Z1
      GOTO 30
   22 P2(1)=X2
      P2(2)=Y1
      P2(3)=Z1
      GOTO 30
   23 P2(1)=X2
      P2(2)=Y2
      P2(3)=Z1
      GOTO 30
   24 P2(1)=X1
      P2(2)=Y2
      P2(3)=Z1
      GOTO 30
   25 P2(1)=X1
      P2(2)=Y1
      P2(3)=Z2
      GOTO 30
   26 P2(1)=X2
      P2(2)=Y1
      P2(3)=Z2
      GOTO 30
   27 P2(1)=X2
      P2(2)=Y2
      P2(3)=Z2
      GOTO 30
   28 P2(1)=X1
      P2(2)=Y2
      P2(3)=Z2
   30 CONTINUE
      XLONGA = 0.
      DO JJ =1,3
       XLONGA = XLONGA + (P2(JJ) -P1(JJ) )**2
      ENDDO
      XLONGA = SQRT(XLONGA)
      XXF = XLONG/XLONGA
C ON LIMITE LE COEFF DE DEFORMATION
      XXF = MIN(XXF,2.5)
C
      DO 100 K=1,3
  100 XT(K)=DIREC(I,K)
      IDON(1)=IEC(I)
      IDON(2)=IREF(I)
      IDON(3)=MODG(I)
      IDON(4)=NGRAD(I)
      IDON(5)=NSUB(I)
      IDON(6)=NF(I)
      RDON(3)=XTIR(I) * XXF
      RDON(4)=XHX(I)
      RDON(5)=XHY(I)  * XXF
      RDON(6)=XEP(I)
      RDON(7)=XINT(I)
      IL=KL(I)
      DO 101 K=1,15
  101 LEG(K)=KLEG(I,K)
      IPL=IPLA(I)
      CALL TAX3D(P1,P2,V1,V2,XT,XO,EC,IG,VMI,VMA)
    1 CONTINUE
      END
