      SUBROUTINE CRM3T1(X,Y,Z,SURFAC,AE)
C **********************************************************************
C                     SP:CRM3T1
C **********************************************************************
C    BUT:
C ************
C CALCUL EFFECTIF DE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C THERMIQUE EN FORMULATION MIXTE,ELEMENT:TETR M3T1
C **********************************************************************
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,JUILLET 1980
C **********************************************************************
C ......................................................................
      DOUBLE PRECISION AE,XK,SURFAC,A
      DIMENSION X(*),Y(*),Z(*),SURFAC(*),AE( *)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(6),XX(5),YY(5),
     +ZZ(5),XD(4),YD(4),ZD(4),D1,D2,D3,D4,D,A(6),SENS(4),XNT(954)
C *******************************************************
C ALCUL DU SIGNE DE CHAQUE FACE
C *******************************************************
      CALL SGNTET(X,Y,Z,XX,YY,ZZ,XD,YD,ZD,SENS)
C
C CALCUL DU DETERMINANT DE LA MATRICE JACOBIENNE
C
      D=XX(1)*YY(2)*ZZ(3)-XX(1)*ZZ(2)*YY(3)+
     +YY(1)*ZZ(2)*XX(3)-YY(1)*XX(2)*ZZ(3)
     ++ZZ(1)*XX(2)*YY(3)-ZZ(1)*XX(3)*YY(2)
      D=ABS(D)
C
      CALL COETET(XK,XX,YY,ZZ,D,A)
C
C **********************************************************************
C ALCUL DE LA MATRICE ELEMENTAIRE DE RIGIDITE
C **********************************************************************
      AE(1)=(A(1)+A(2)+6*A(3)+A(4)-4*A(5)-4*A(6))*0.0666666666666666D0
      AE(2)=(-3*A(1)+2*A(2)-3*A(3)-3*A(4)+12*A(5)-3*A(6))*
     +0.0333333333333333D0
      AE(3)=(6*A(1)+A(2)+A(3)-4*A(4)-4*A(5)+A(6))*0.0666666666666666D0
      AE(4)=(2*A(1)-3*A(2)-3*A(3)-3*A(4)-3*A(5)+12*A(6))*
     +0.0333333333333333D0
      AE(5)=(-3*A(1)-3*A(2)+2*A(3)+12*A(4)-3*A(5)-3*A(6))*
     +0.0333333333333333D0
      AE(6)=(A(1)+6*A(2)+A(3)-4*A(4)+A(5)-4*A(6))*0.0666666666666666D0
      AE(7)=(2*A(1)+2*A(2)-3*A(3)+2*A(4)-3*A(5)-3*A(6))*
     +0.0333333333333333D0
      AE(8)=(-3*A(1)+2*A(2)+2*A(3)-3*A(4)-3*A(5)+2*A(6))*
     +0.0333333333333333D0
      AE(9)=(2*A(1)-3*A(2)+2*A(3)-3*A(4)+2*A(5)-3*A(6))*
     +0.0333333333333333D0
C
      AE(10)=(A(1)+A(2)+A(3)+A(4)+A(5)+A(6))*0.0666666666666666D0
      AE(2)=AE(2)*SENS(1)*SENS(2)
      AE(4)=AE(4)*SENS(1)*SENS(3)
      AE(5)=AE(5)*SENS(2)*SENS(3)
      AE(7)=AE(7)*SENS(1)*SENS(4)
      AE(8)=AE(8)*SENS(2)*SENS(4)
      AE(9)=AE(9)*SENS(3)*SENS(4)
      DO9 I=1,4
               DO10 J=I,4
               N1=(J-1)*J/2+I
               AE(N1)=AE(N1)+(6.D+06)*SENS(I)*SENS(J)/D
   10          CONTINUE
    9 CONTINUE
C **********************************************************************
C ONTRIBUTION DES INTEGRALES DE BORD
C **********************************************************************
      IF(SURFAC(1)) 1,2,1
    1 D1=XD(1)*XD(1)+YD(1)*YD(1)+ZD(1)*ZD(1)
      D1=SQRT(D1)
      AE(1)=AE(1)+2./(D1*SURFAC(1))
    2 IF(SURFAC(2)) 3,4,3
    3 D2=XD(2)*XD(2)+YD(2)*YD(2)+ZD(2)*ZD(2)
      D2=SQRT(D2)
      AE(3)=AE(3)+2./(D2*SURFAC(2))
    4 IF(SURFAC(3)) 5,6,5
    5 D3=XD(3)*XD(3)+YD(3)*YD(3)+ZD(3)*ZD(3)
      D3=SQRT(D3)
      AE(6)=AE(6)+2./(D3*SURFAC(3))
    6 IF(SURFAC(4)) 7,8,7
    7 D4=XD(4)*XD(4)+YD(4)*YD(4)+ZD(4)*ZD(4)
      D4=SQRT(D4)
      AE(10)=AE(10)+2./(D4*SURFAC(4))
    8 RETURN
      END
