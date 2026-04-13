      SUBROUTINE CRM3H1(X,Y,Z,SURFAC,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----
C CALCUL EFFECTIF DE LA MATRICE DE RIGIDITE DE L ELEMENT HEXA M3H1
C ELEMENT MIXTE THERMIQUE EN DIMENSION 3
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M,LAB:LAN189,PARIS,JANVIER 1981
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ......................................................................
C
      DOUBLE PRECISION XK,AA,BB,DD,XD1,XD2,XD3,DET,AB,DDINV,
     +       AE,SURFAC,PFB,PB1,PB2,PB3,PB4,PB5,PB6,PM,PN,PK
      DIMENSION X(*),Y(*),Z(*),SURFAC(*),AE( *),PM(8),PN(8),PK(8)
      COMMON/THELA0/INDICV,INDICS,INDICP(8),XK(6),AA(3,10),BB(3,16),
     +              DD(3,3),XD1,XD2,XD3,DET,AB(6),PFB(8,21),PB4(8,16),
     +              XX(12),YY(12),ZZ(12),XD(9),SENS(6),I,J,XNT(3),
     +              DDINV(3,3),BIDON(142)
      COMMON /PFB/ PB1(8,10),PB2(8,10),PB3(8,10),PB5(8,16),PB6(8,16)
      DATA PM/0.211324865405187D0,0.788675134594813D0
     +,0.788675134594813D0,0.211324865405187D0
     +,0.211324865405187D0,0.788675134594813D0
     +,0.788675134594813D0,0.211324865405187D0/
      DATA PN/0.211324865405187D0,0.211324865405187D0
     +,0.788675134594813D0,0.788675134594813D0
     +,0.211324865405187D0,0.211324865405187D0
     +,0.788675134594813D0,0.788675134594813D0/
      DATA PK/0.211324865405187D0,0.211324865405187D0
     +,0.211324865405187D0,0.211324865405187D0
     +,0.788675134594813D0,0.788675134594813D0
     +,0.788675134594813D0,0.788675134594813D0/
C
      CALL SGNHEX(X,Y,Z,XD,SENS)
C
      CALL DIF3H1(X,Y,Z,XX,YY,ZZ)
C
      CALL COEHEX(XX,YY,ZZ,XK,AA,BB)
C
C **********************************************************************
C INITIALISATION DE LA MATRICE DE RIGIDITE
C **********************************************************************
      DO6 I=1,21
      AE(I)=0.D0
    6 CONTINUE
C
      IF(LCPT.GT.1) GOTO1
C
      DO2 I=1,8
      PFB(I,1)=PM(I)*PM(I)
      PFB(I,2)=PM(I)*PN(I)
      PFB(I,3)=PM(I)*PK(I)
      PFB(I,4)=PM(I)*(PM(I)-1.D0)
      PFB(I,5)=PM(I)*(PN(I)-1.D0)
      PFB(I,6)=PM(I)*(PK(I)-1.D0)
      PFB(I,7)=PN(I)*PN(I)
      PFB(I,8)=PN(I)*PK(I)
      PFB(I,9)=PN(I)*(PM(I)-1.D0)
      PFB(I,10)=PN(I)*(PN(I)-1.D0)
      PFB(I,11)=PN(I)*(PK(I)-1.D0)
      PFB(I,12)=PK(I)*PK(I)
      PFB(I,13)=PK(I)*(PM(I)-1.D0)
      PFB(I,14)=PK(I)*(PN(I)-1.D0)
      PFB(I,15)=PK(I)*(PK(I)-1.D0)
      PFB(I,16)=(PM(I)-1.D0)*(PM(I)-1.D0)
      PFB(I,17)=(PM(I)-1.D0)*(PN(I)-1.D0)
      PFB(I,18)=(PM(I)-1.D0)*(PK(I)-1.D0)
      PFB(I,19)=(PN(I)-1.D0)*(PN(I)-1.D0)
      PFB(I,20)=(PN(I)-1.D0)*(PK(I)-1.D0)
      PFB(I,21)=(PK(I)-1.D0)*(PK(I)-1.D0)
C
      PB1(I,1)=PFB(I,20)*PFB(I,20)*0.125D0
      PB1(I,2)=-PFB(I,20)*PFB(I,11)*0.25D0
      PB1(I,3)=PFB(I,20)*PFB(I,8)*0.25D0
      PB1(I,4)=-PFB(I,20)*PFB(I,14)*0.25D0
      PB1(I,5)=PFB(I,11)*PFB(I,11)*0.125D0
      PB1(I,6)=-PFB(I,11)*PFB(I,8)*0.25D0
      PB1(I,7)=PFB(I,11)*PFB(I,14)*0.25D0
      PB1(I,8)=PFB(I,8)*PFB(I,8)*0.125D0
      PB1(I,9)=-PFB(I,8)*PFB(I,14)*0.25D0
      PB1(I,10)=PFB(I,14)*PFB(I,14)*0.125D0
C
      PB2(I,1)=PFB(I,18)*PFB(I,18)*0.125D0
      PB2(I,2)=-PFB(I,6)*PFB(I,18)*0.25D0
      PB2(I,3)=PFB(I,18)*PFB(I,3)*0.25D0
      PB2(I,4)=-PFB(I,18)*PFB(I,13)*0.25D0
      PB2(I,5)=PFB(I,6)*PFB(I,6)*0.125D0
      PB2(I,6)=-PFB(I,6)*PFB(I,3)*0.25D0
      PB2(I,7)=PFB(I,6)*PFB(I,13)*0.25D0
      PB2(I,8)=PFB(I,3)*PFB(I,3)*0.125D0
      PB2(I,9)=-PFB(I,3)*PFB(I,13)*0.25D0
      PB2(I,10)=PFB(I,13)*PFB(I,13)*0.125D0
C
      PB3(I,1)=PFB(I,17)*PFB(I,17)*0.125D0
      PB3(I,2)=-PFB(I,17)*PFB(I,5)*0.25D0
      PB3(I,3)=PFB(I,17)*PFB(I,2)*0.25D0
      PB3(I,4)=-PFB(I,17)*PFB(I,9)*0.25D0
      PB3(I,5)=PFB(I,5)*PFB(I,5)*0.125D0
      PB3(I,6)=-PFB(I,5)*PFB(I,2)*0.25D0
      PB3(I,7)=PFB(I,5)*PFB(I,9)*0.25D0
      PB3(I,8)=PFB(I,2)*PFB(I,2)*0.125D0
      PB3(I,9)=-PFB(I,2)*PFB(I,9)*0.25D0
      PB3(I,10)=PFB(I,9)*PFB(I,9)*0.125D0
C
      PB4(I,1)=PFB(I,20)*PFB(I,18)*0.125D0
      PB4(I,2)=-PFB(I,20)*PFB(I,6)*0.125D0
      PB4(I,3)=PFB(I,20)*PFB(I,3)*0.125D0
      PB4(I,4)=-PFB(I,20)*PFB(I,13)*0.125D0
      PB4(I,5)=-PFB(I,11)*PFB(I,18)*0.125D0
      PB4(I,6)=PFB(I,11)*PFB(I,6)*0.125D0
      PB4(I,7)=-PFB(I,11)*PFB(I,3)*0.125D0
      PB4(I,8)=PFB(I,11)*PFB(I,13)*0.125D0
      PB4(I,9)=PFB(I,8)*PFB(I,18)*0.125D0
      PB4(I,10)=-PFB(I,8)*PFB(I,6)*0.125D0
      PB4(I,11)=PFB(I,8)*PFB(I,3)*0.125D0
      PB4(I,12)=-PFB(I,8)*PFB(I,13)*0.125D0
      PB4(I,13)=-PFB(I,14)*PFB(I,18)*0.125D0
      PB4(I,14)=PFB(I,14)*PFB(I,6)*0.125D0
      PB4(I,15)=-PFB(I,14)*PFB(I,3)*0.125D0
      PB4(I,16)=PFB(I,14)*PFB(I,13)*0.125D0
C
      PB5(I,1)=PFB(I,20)*PFB(I,17)*0.125D0
      PB5(I,2)=-PFB(I,20)*PFB(I,5)*0.125D0
      PB5(I,3)=PFB(I,20)*PFB(I,2)*0.125D0
      PB5(I,4)=-PFB(I,20)*PFB(I,9)*0.125D0
      PB5(I,5)=-PFB(I,11)*PFB(I,17)*0.125D0
      PB5(I,6)=PFB(I,11)*PFB(I,5)*0.125D0
      PB5(I,7)=-PFB(I,11)*PFB(I,2)*0.125D0
      PB5(I,8)=PFB(I,11)*PFB(I,9)*0.125D0
      PB5(I,9)=PFB(I,8)*PFB(I,17)*0.125D0
      PB5(I,10)=-PFB(I,8)*PFB(I,5)*0.125D0
      PB5(I,11)=PFB(I,8)*PFB(I,2)*0.125D0
      PB5(I,12)=-PFB(I,8)*PFB(I,9)*0.125D0
      PB5(I,13)=-PFB(I,14)*PFB(I,17)*0.125D0
      PB5(I,14)=PFB(I,14)*PFB(I,5)*0.125D0
      PB5(I,15)=-PFB(I,14)*PFB(I,2)*0.125D0
      PB5(I,16)=PFB(I,14)*PFB(I,9)*0.125D0
C
      PB6(I,1)=PFB(I,18)*PFB(I,17)*0.125D0
      PB6(I,2)=-PFB(I,18)*PFB(I,5)*0.125D0
      PB6(I,3)=PFB(I,18)*PFB(I,2)*0.125D0
      PB6(I,4)=-PFB(I,18)*PFB(I,9)*0.125D0
      PB6(I,5)=-PFB(I,6)*PFB(I,17)*0.125D0
      PB6(I,6)=PFB(I,6)*PFB(I,5)*0.125D0
      PB6(I,7)=-PFB(I,6)*PFB(I,2)*0.125D0
      PB6(I,8)=PFB(I,6)*PFB(I,9)*0.125D0
      PB6(I,9)=PFB(I,3)*PFB(I,17)*0.125D0
      PB6(I,10)=-PFB(I,3)*PFB(I,5)*0.125D0
      PB6(I,11)=PFB(I,3)*PFB(I,2)*0.125D0
      PB6(I,12)=-PFB(I,3)*PFB(I,9)*0.125D0
      PB6(I,13)=-PFB(I,13)*PFB(I,17)*0.125D0
      PB6(I,14)=PFB(I,13)*PFB(I,5)*0.125D0
      PB6(I,15)=-PFB(I,13)*PFB(I,2)*0.125D0
      PB6(I,16)=PFB(I,13)*PFB(I,9)*0.125D0
C
    2 CONTINUE
    1 DO3 I=1,8
      DD(1,1)=PFB(I,20)*XX(1)-PFB(I,11)*XX(2)
     ++PFB(I,8)*XX(3)-PFB(I,14)*XX(4)
      DD(2,1)=PFB(I,20)*YY(1)-PFB(I,11)*YY(2)
     ++PFB(I,8)*YY(3)-PFB(I,14)*YY(4)
      DD(3,1)=PFB(I,20)*ZZ(1)-PFB(I,11)*ZZ(2)
     ++PFB(I,8)*ZZ(3)-PFB(I,14)*ZZ(4)
C
      DD(1,2)=PFB(I,18)*XX(5)-PFB(I,6)*XX(6)
     ++PFB(I,3)*XX(7)-PFB(I,13)*XX(8)
      DD(2,2)=PFB(I,18)*YY(5)-PFB(I,6)*YY(6)
     ++PFB(I,3)*YY(7)-PFB(I,13)*YY(8)
      DD(3,2)=PFB(I,18)*ZZ(5)-PFB(I,6)*ZZ(6)
     ++PFB(I,3)*ZZ(7)-PFB(I,13)*ZZ(8)
C
      DD(1,3) = PFB(I,17)*XX(9)-PFB(I,5)*XX(10)
     +         +PFB(I,2)*XX(11)-PFB(I,9)*XX(12)
      DD(2,3) = PFB(I,17)*YY(9)-PFB(I,5)*YY(10)
     +         +PFB(I,2)*YY(11)-PFB(I,9)*YY(12)
      DD(3,3) = PFB(I,17)*ZZ(9)-PFB(I,5)*ZZ(10)
     +         +PFB(I,2)*ZZ(11)-PFB(I,9)*ZZ(12)
      CALL AINV3D(DD,DDINV,DET)
      DET = DABS(DET)
      AB(1)=AA(1,1)*PB1(I,1)+AA(1,2)*PB1(I,2)
     ++AA(1,3)*PB1(I,3)+AA(1,4)*PB1(I,4)+AA(1,5)*PB1(I,5)
     ++AA(1,6)*PB1(I,6)+AA(1,7)*PB1(I,7)+AA(1,8)*PB1(I,8)
     ++AA(1,9)*PB1(I,9)+AA(1,10)*PB1(I,10)
      AB(1)=AB(1)/DET
C
      AB(2)=AA(2,1)*PB2(I,1)+AA(2,2)*PB2(I,2)
     ++AA(2,3)*PB2(I,3)+AA(2,4)*PB2(I,4)+AA(2,5)*PB2(I,5)
     ++AA(2,6)*PB2(I,6)+AA(2,7)*PB2(I,7)+AA(2,8)*PB2(I,8)
     ++AA(2,9)*PB2(I,9)+AA(2,10)*PB2(I,10)
      AB(2)=AB(2)/DET
C
      AB(3)=AA(3,1)*PB3(I,1)+AA(3,2)*PB3(I,2)
     ++AA(3,3)*PB3(I,3)+AA(3,4)*PB3(I,4)+AA(3,5)*PB3(I,5)
     ++AA(3,6)*PB3(I,6)+AA(3,7)*PB3(I,7)+AA(3,8)*PB3(I,8)
     ++AA(3,9)*PB3(I,9)+AA(3,10)*PB3(I,10)
      AB(3)=AB(3)/DET
C
      AB(4)=BB(1,1)*PB4(I,1)+BB(1,2)*PB4(I,2)+BB(1,3)*PB4(I,3)
     ++BB(1,4)*PB4(I,4)+BB(1,5)*PB4(I,5)+BB(1,6)*PB4(I,6)
     ++BB(1,7)*PB4(I,7)+BB(1,8)*PB4(I,8)+BB(1,9)*PB4(I,9)
     ++BB(1,10)*PB4(I,10)+BB(1,11)*PB4(I,11)+BB(1,12)*PB4(I,12)
     ++BB(1,13)*PB4(I,13)+BB(1,14)*PB4(I,14)+BB(1,15)*PB4(I,15)
     ++BB(1,16)*PB4(I,16)
      AB(4)=AB(4)/DET
C
      AB(5)=BB(2,1)*PB5(I,1)+BB(2,2)*PB5(I,2)+BB(2,3)*PB5(I,3)
     ++BB(2,4)*PB5(I,4)+BB(2,5)*PB5(I,5)+BB(2,6)*PB5(I,6)
     ++BB(2,7)*PB5(I,7)+BB(2,8)*PB5(I,8)+BB(2,9)*PB5(I,9)
     ++BB(2,10)*PB5(I,10)+BB(2,11)*PB5(I,11)+BB(2,12)*PB5(I,12)
     ++BB(2,13)*PB5(I,13)+BB(2,14)*PB5(I,14)+BB(2,15)*PB5(I,15)
     ++BB(2,16)*PB5(I,16)
      AB(5)=AB(5)/DET
C
      AB(6)=BB(3,1)*PB6(I,1)+BB(3,2)*PB6(I,2)+BB(3,3)*PB6(I,3)
     ++BB(3,4)*PB6(I,4)+BB(3,5)*PB6(I,5)+BB(3,6)*PB6(I,6)
     ++BB(3,7)*PB6(I,7)+BB(3,8)*PB6(I,8)+BB(3,9)*PB6(I,9)
     ++BB(3,10)*PB6(I,10)+BB(3,11)*PB6(I,11)+BB(3,12)*PB6(I,12)
     ++BB(3,13)*PB6(I,13)+BB(3,14)*PB6(I,14)+BB(3,15)*PB6(I,15)
     ++BB(3,16)*PB6(I,16)
      AB(6)=AB(6)/DET
C
      AE(1)=AE(1)+AB(3)*PFB(I,21)
      AE(2)=AE(2)+AB(5)*PFB(I,18)
      AE(3)=AE(3)+AB(1)*PFB(I,16)
      AE(4)=AE(4)+AB(6)*PFB(I,20)
      AE(5)=AE(5)+AB(4)*PFB(I,17)
      AE(6)=AE(6)+AB(2)*PFB(I,19)
      AE(7)=AE(7)+AB(3)*PFB(I,15)
      AE(8)=AE(8)+AB(5)*PFB(I,13)
      AE(9)=AE(9)+AB(6)*PFB(I,14)
      AE(10)=AE(10)+AB(3)*PFB(I,12)
      AE(11)=AE(11)+AB(5)*PFB(I,6)
      AE(12)=AE(12)+AB(1)*PFB(I,4)
      AE(13)=AE(13)+AB(4)*PFB(I,5)
      AE(14)=AE(14)+AB(5)*PFB(I,3)
      AE(15)=AE(15)+AB(1)*PFB(I,1)
      AE(16)=AE(16)+AB(6)*PFB(I,11)
      AE(17)=AE(17)+AB(4)*PFB(I,9)
      AE(18)=AE(18)+AB(2)*PFB(I,10)
      AE(19)=AE(19)+AB(6)*PFB(I,8)
      AE(20)=AE(20)+AB(4)*PFB(I,2)
      AE(21)=AE(21)+AB(2)*PFB(I,7)
    3 CONTINUE
C
C **********************************************************************
C CONTRIBUTION DES INTEGRALES DE BORD
C **********************************************************************
      IF(SURFAC(1)) 10,11,10
   10 CALL CO1HEX(XX(1),YY(1),ZZ(1),XX(5),YY(5),ZZ(5)
     +,XX(2),YY(2),ZZ(2),XX(6),YY(6),ZZ(6),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(1)=AE(1)+1.D0/(XD1*SURFAC(1))
   11 IF(SURFAC(2)) 12,13,12
   12 CALL CO1HEX(XX(5),YY(5),ZZ(5),XX(9),YY(9),ZZ(9)
     +,XX(8),YY(8),ZZ(8),XX(12),YY(12),ZZ(12),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(3)=AE(3)+1.D0/(XD1*SURFAC(2))
   13 IF(SURFAC(3)) 14,15,14
   14 CALL CO1HEX(XX(9),YY(9),ZZ(9),XX(1),YY(1),ZZ(1)
     +,XX(10),YY(10),ZZ(10),XX(4),YY(4),ZZ(4),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(6)=AE(6)+1.D0/(XD1*SURFAC(3))
   15 IF(SURFAC(4)) 16,17,16
   16 CALL CO1HEX(XX(8),YY(8),ZZ(8),XX(4),YY(4),ZZ(4)
     +,XX(7),YY(7),ZZ(7),XX(3),YY(3),ZZ(3),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(10)=AE(10)+1.D0/(XD1*SURFAC(4))
   17 IF(SURFAC(5)) 18,19,18
   18 CALL CO1HEX(XX(10),YY(10),ZZ(10),XX(6),YY(6),ZZ(6)
     +,XX(11),YY(11),ZZ(11),XX(7),YY(7),ZZ(7),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(15)=AE(15)+1.D0/(XD1*SURFAC(5))
   19 IF(SURFAC(6)) 20,21,20
   20 CALL CO1HEX(XX(2),YY(2),ZZ(2),XX(12),YY(12),ZZ(12)
     +,XX(3),YY(3),ZZ(3),XX(11),YY(11),ZZ(11),XD)
      XD1=XD(1)+XD(2)*0.5D0+XD(3)*0.5D0
      XD1=XD1*XD1
      XD2=XD(4)+XD(5)*0.5D0+XD(6)*0.5D0
      XD2=XD2*XD2
      XD3=XD(7)+XD(8)*0.5D0+XD(9)*0.5D0
      XD3=XD3*XD3
      XD1=DSQRT(XD1+XD2+XD3)
      AE(21)=AE(21)+1.D0/(XD1*SURFAC(6))
C
C ALCUL DU DETERMINANT AU BARYCENTRE DU CUBE
C
   21 DD(1,1)=XX(1)*0.25D0+XX(2)*0.25D0+XX(3)*0.25D0+XX(4)*0.25D0
      DD(1,2)=YY(1)*0.25D0+YY(2)*0.25D0+YY(3)*0.25D0+YY(4)*0.25D0
      DD(1,3)=ZZ(1)*0.25D0+ZZ(2)*0.25D0+ZZ(3)*0.25D0+ZZ(4)*0.25D0
      DD(2,1)=XX(5)*0.25D0+XX(6)*0.25D0+XX(7)*0.25D0+XX(8)*0.25D0
      DD(2,2)=YY(5)*0.25D0+YY(6)*0.25D0+YY(7)*0.25D0+YY(8)*0.25D0
      DD(2,3)=ZZ(5)*0.25D0+ZZ(6)*0.25D0+ZZ(7)*0.25D0+ZZ(8)*0.25D0
      DD(3,1)=XX(9)*0.25D0+XX(10)*0.25D0+XX(11)*0.25D0+XX(12)*0.25D0
      DD(3,2)=YY(9)*0.25D0+YY(10)*0.25D0+YY(11)*0.25D0+YY(12)*0.25D0
      DD(3,3)=ZZ(9)*0.25D0+ZZ(10)*0.25D0+ZZ(11)*0.25D0+ZZ(12)*0.25D0
      CALL AINV3D(DD,DDINV,DET)
      DET = DABS(DET)
C
      DO4 J=1,6
               DO5I=1,J
               II=(J-1)*J/2+I
               AE(II)=AE(II)+(1.D+06)/DET
               AE(II)=AE(II)*SENS(I)*SENS(J)
    5          CONTINUE
    4 CONTINUE
C
      END
