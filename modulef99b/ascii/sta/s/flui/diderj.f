      SUBROUTINE DIDERJ(U,F,SM,COUT,IBU1,IBU2,JBU,AJAI,VAR,NSU,
     +ADIU,LBAU,J21,ITRI,IQUA,X,Y,SI)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  INRIA
C               C. BOURGOIN  -  STAGE SNCF  -
C ----------------------------------------------------------------------
C
C     CALCUL DE : (J'(U),V)
C                 SECOND MEMBRE DE L'EQUATION  3.GRADCO
C
C     EN ENTREE :
C                  U         CONTIENT  U(M)
C                  F         CONTIENT LA CONTRIBUTION AU SECOND MEMBRE
C                            DE LA FORCE EXTERIEURE
C                  PARAMETRES HABITUELS...
C
C     EN SORTIE :
C                  SM        CONTIENT LE SECOND MEMBRE DE L'EQUATION
C                            3.GRADCO
C                  COUT      CONTIENT  J( U )
C
C
C     VECTEURS DE TRAVAIL :
C                  SM        CONTIENT D'ABORD LE SECOND MEMBRE DE
C                            L'EQUATION 2.GRADCO
C                  SI        CONTIENT LA SOLUTION DE L'EQUATION
C                            2.GRADCO
C     ATTENTION  LE SOUS-PROGRAMME  ASSESM  AVEC ICOD=2 N'UTILISE PAS
C                SON DEUXIEME ARGUMENT (VECTEUR PRESSION) ON NE PASSE
C                DONC QU'UN REEL EN ARGUMENT ( VOIR  DIETAT  ).
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION U(*),F(*),SM(*),GRAD(6,2),AJAI(2,2,*),VAR(2,*),
     +ADIU(*),CI1,CI2,COIP,CI,CJ,CK,ANU,AK2,AK3,ALPHA,EPS,COUT,C,
     +DETA,PS1,PS2,UK1,UK2,DS1X,DS2X,DS1Y,DS2Y,
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,
     +DF11(9),DF12(9),DF22(9),DF21(9),
     +KS1(6),KS2(6),BGUSI1(6),BGUSI2(6),UGBA(6,6),
     +C10,C815,C60,C415,C15,
     +DU1X,DU2X,DU1Y,DU2Y,S1,S2,AUX,UGB,U1,U2,SI(*),
     +DBX(6,6),DBY(6,6)
      DIMENSION IBU1(*),IBU2(*),JBU(*),NSU(6,*),LBAU(*),X(*),Y(*)
      DIMENSION J21(*) ,ITRI(6,*),IQUA(8,*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
C
      DATA DBX/ -3.0 , 1.0 , 1.0 , -1.0 , 1.0 , -1.0 ,
     +          -1.0 , 3.0 , -1.0 , 2*1.0 , -1.0 ,
     +          6*0.0 ,    4.0 , -4.0 , 2*0.0 , -2.0 , 2.0 ,
     +          2*0.0,4.0,0.0,2*2.0,  2*0.0 , -4.0 , 0.0 , 2*-2.0 /
      DATA DBY/ -3.0 , 2*1.0 , -1.0 , 1.0 , -1.0 ,    6*0.0 ,
     +          2*-1.0 , 3.0 , -1.0 , 2*1.0 ,
     +          0.0 , -4.0 , 0.0 , 2*-2.0 , 0.0 ,
     +          0.0 , 4.0 ,   0.0 , 2*2.0 , 0.0 ,
     +          4.0 , 0.0 , -4.0 , 2.0 , -2.0 , 0.0 /
C
C     INITIALISATIONS
      C10=1.0/60.0
      C815=8.0/90.0
      C60=-1.0/360.0
      C415=4.0/90.0
      C15=-1.0/90.0
C
      DO 5 I=1,NSTU2
      SM(I)=0.
    5 CONTINUE
C
C     CALCUL DE L'ETAT : SI ET DU COUT
C
      CALL DIETAT(U,F,SI,SM,COUT,IBU1,IBU2,JBU,ADIU,
     + LBAU,AJAI,VAR,NSU,J21,ITRI,IQUA,X,Y)
C
C     CALCUL DE : (J'(U),V)
      NT2=0
C
C     TRIANGLES DROITS
C
      IF (NBTRID.EQ.0) GO TO 100
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 70 NT=NT1,NT2
      DETA=VAR(1,NT)
C
C     CALCUL DE : P(SI)
C
      PS1=0.
      PS2=0.
      DO 10 J=4,6
      NK2=ITRI(J,NT)*2
      NK1=NK2-1
      PS1=PS1+SI(NK1)
      PS2=PS2+SI(NK2)
   10 CONTINUE
      PS1=2.*PS1*DETA/3.
      PS2=2.*PS2*DETA/3.
C
      DO 40 K=1,3
C
C     VALEURS D'U AU POINT D'INTEGRATION K
C
      NK2=ITRI(K+3,NT)*2
      NK1=NK2-1
      UK1=U(NK1)
      UK2=U(NK2)
C
C     DERIVEES D'U ET SI AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2X=0.
      DU1Y=0.
      DU2Y=0.
      DO 20 J=1,6
      GRAD(J,1)=AJAI(1,1,NT)*CI1(K,J)+AJAI(1,2,NT)*CI2(K,J)
      GRAD(J,2)=AJAI(2,1,NT)*CI1(K,J)+AJAI(2,2,NT)*CI2(K,J)
      UGB=UK1*GRAD(J,1)+UK2*GRAD(J,2)
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1)+PS1*UGB
      SM(NJ2)=SM(NJ2)+PS2*UGB
C      S1=SI(NJ1)
C      S2=SI(NJ2)
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*GRAD(J,1)
      DU2X=DU2X+U2*GRAD(J,1)
      DU1Y=DU1Y+U1*GRAD(J,2)
      DU2Y=DU2Y+U2*GRAD(J,2)
   20 CONTINUE
C
C     CONTRIBUTIONS
C
      SM(NK1)=SM(NK1)+PS1*DU1X+PS2*DU2X
      SM(NK2)=SM(NK2)+PS1*DU1Y+PS2*DU2Y
C
   40 CONTINUE
   70 CONTINUE
C
C     ELEMENTS TRIANGULAIRES COURBES
C
  100 IF (NBTRIC.EQ.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      DO 170 NT=NT1,NT2
C
C
      NJ1=ITRI(1,NT)
      NJ2=ITRI(2,NT)
      NJ3=ITRI(3,NT)
      NJ4=ITRI(4,NT)
      NJ5=ITRI(5,NT)
      NJ6=ITRI(6,NT)
      NJ1=J21(NJ1)
      NJ2=J21(NJ2)
      NJ3=J21(NJ3)
      NJ4=J21(NJ4)
      NJ5=J21(NJ5)
      NJ6=J21(NJ6)
C
      X21  = (X(NJ2))-(X(NJ1))
      X31  = (X(NJ3))-(X(NJ1))
      X41  = (X(NJ4))-(X(NJ1))
      X42  = (X(NJ4))-(X(NJ2))
      X54  = (X(NJ5))-(X(NJ4))
      X61  = (X(NJ6))-(X(NJ1))
      X63  = (X(NJ6))-(X(NJ3))
      X65  = (X(NJ6))-(X(NJ5))
C
C
      Y21  = (Y(NJ2))-(Y(NJ1))
      Y31  = (Y(NJ3))-(Y(NJ1))
      Y41  = (Y(NJ4))-(Y(NJ1))
      Y42  = (Y(NJ4))-(Y(NJ2))
      Y54  = (Y(NJ5))-(Y(NJ4))
      Y61  = (Y(NJ6))-(Y(NJ1))
      Y63  = (Y(NJ6))-(Y(NJ3))
      Y65  = (Y(NJ6))-(Y(NJ5))
C
      DF11(1)=3.00*Y61+Y63
      DF11(2)=4.0*Y54-Y31
      DF11(3)=-(3.0*Y63+Y61)
      DF11(4) = 2.00*Y54+Y61+Y63
      DF11(5) = 2.00*Y54-Y61-Y63
      DF11(6) = Y31
C
      DF12(1)=-(3.0*Y41+Y42)
      DF12(2)=3.0*Y42+Y41
      DF12(3)=4.0*Y65+Y21
      DF12(4) = -Y21
      DF12(5) =  2.00*Y65+Y41+Y42
      DF12(6) = (2.00*Y65-Y41-Y42)
C
      DF21(1)=-(3.00*X61+X63)
      DF21(2)=-(4.0*X54-X31)
      DF21(3)=3.0*X63+X61
      DF21(4) = -(2.00*X54+X61+X63)
      DF21(5) = -(2.00*X54-X61-X63)
      DF21(6) = -X31
C
      DF22(1)=3.0*X41+X42
      DF22(2)=-(3.0*X42+X41)
      DF22(3)=-(4.0*X65+X21)
      DF22(4) = X21
      DF22(5) = -(2.00*X65+X41+X42)
      DF22(6) = -(2.00*X65-X41-X42)
C
C     CALCUL DE : P(SI)
C
      DO 140 K=1,6
C
C     VALEURS D'U AU POINT D'INTEGRATION K
C
      NK2=ITRI(K,NT)*2
      NK1=NK2-1
      UK1=U(NK1)
      UK2=U(NK2)
      KS1(K)=SI(NK1)*2
      KS2(K)=SI(NK2)*2
C
C     DERIVEES D'U ET SI AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2X=0.
      DU1Y=0.
      DU2Y=0.
      DO 120 J=1,6
      GRAD(J,1)=DF11(K)*DBX(K,J)+DF12(K)*DBY(K,J)
      GRAD(J,2)=DF21(K)*DBX(K,J)+DF22(K)*DBY(K,J)
      UGBA(J,K)=UK1*GRAD(J,1)+UK2*GRAD(J,2)
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*GRAD(J,1)
      DU2X=DU2X+U2*GRAD(J,1)
      DU1Y=DU1Y+U1*GRAD(J,2)
      DU2Y=DU2Y+U2*GRAD(J,2)
  120 CONTINUE
      BGUSI1(K)= KS1(K)*DU1X+KS2(K)*DU2X
      BGUSI2(K)= KS1(K)*DU1Y+KS2(K)*DU2Y
  140 CONTINUE
C
C     TERME : +2*( ( U*GR )  V  ,P(SI) )
C
      DO 150 J=1,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C10*(UGBA(J,1)*KS1(1)+UGBA(J,2)*KS1(2)+
     +                       UGBA(J,3)*KS1(3))
     + + C815*( UGBA(J,4)*KS1(4)+UGBA(J,5)*KS1(5)+UGBA(J,6)*KS1(6) )
     + + C60*( UGBA(J,2)*KS1(1)+UGBA(J,3)*KS1(1)+UGBA(J,1)*KS1(2)
     + +       UGBA(J,3)*KS1(2)+UGBA(J,1)*KS1(3)+UGBA(J,2)*KS1(3) )
     + + C415*( UGBA(J,5)*KS1(4)+UGBA(J,6)*KS1(4)+UGBA(J,6)*KS1(5)
     + +        UGBA(J,4)*KS1(5)+UGBA(J,4)*KS1(6)+UGBA(J,5)*KS1(6) )
     + + C15*(  UGBA(J,1)*KS1(5)+UGBA(J,2)*KS1(6)+UGBA(J,3)*KS1(4)
     + +        UGBA(J,5)*KS1(1)+UGBA(J,6)*KS1(2)+UGBA(J,4)*KS1(3) )
C
      SM(NJ2)=SM(NJ2) + C10*(UGBA(J,1)*KS2(1)+UGBA(J,2)*KS2(2)+
     +                       UGBA(J,3)*KS2(3))
     + + C815*( UGBA(J,4)*KS2(4)+UGBA(J,5)*KS2(5)+UGBA(J,6)*KS2(6) )
     + + C60*( UGBA(J,2)*KS2(1)+UGBA(J,3)*KS2(1)+UGBA(J,1)*KS2(2)
     + +       UGBA(J,3)*KS2(2)+UGBA(J,1)*KS2(3)+UGBA(J,2)*KS2(3) )
     + + C415*( UGBA(J,5)*KS2(4)+UGBA(J,6)*KS2(4)+UGBA(J,6)*KS2(5)
     + +        UGBA(J,4)*KS2(5)+UGBA(J,4)*KS2(6)+UGBA(J,5)*KS2(6) )
     + + C15*(  UGBA(J,1)*KS2(5)+UGBA(J,2)*KS2(6)+UGBA(J,3)*KS2(4)
     + +        UGBA(J,5)*KS2(1)+UGBA(J,6)*KS2(2)+UGBA(J,4)*KS2(3) )
  150 CONTINUE
C
C     TERME : +2*( ( V*GR )  U  ,P(SI) )
C
      NJ2=ITRI(1,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C10*BGUSI1(1) + C60*( BGUSI1(2) + BGUSI1(3) )
     +          + BGUSI1(5)*C15
      SM(NJ2)=SM(NJ2) + C10*BGUSI2(1) + C60*( BGUSI2(2) + BGUSI2(3) )
     +          + BGUSI2(5)*C15
      NJ2=ITRI(2,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C10*BGUSI1(2) + C60*( BGUSI1(1) + BGUSI1(3) )
     +          + BGUSI1(6)*C15
      SM(NJ2)=SM(NJ2) + C10*BGUSI2(2) + C60*( BGUSI2(1) + BGUSI2(3) )
     +          + BGUSI2(6)*C15
      NJ2=ITRI(3,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C10*BGUSI1(3) + C60*( BGUSI1(1) + BGUSI1(2) )
     +          + BGUSI1(4)*C15
      SM(NJ2)=SM(NJ2) + C10*BGUSI2(3) + C60*( BGUSI2(1) + BGUSI2(2) )
     +          + BGUSI2(4)*C15
      NJ2=ITRI(4,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C815*BGUSI1(4) + C415*( BGUSI1(6) + BGUSI1(5) )
     +          + BGUSI1(3)*C15
      SM(NJ2)=SM(NJ2) + C815*BGUSI2(4) + C415*( BGUSI2(6) + BGUSI2(5) )
     +          + BGUSI2(3)*C15
      NJ2=ITRI(5,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C815*BGUSI1(5) + C415*( BGUSI1(6) + BGUSI1(4) )
     +          + BGUSI1(1)*C15
      SM(NJ2)=SM(NJ2) + C815*BGUSI2(5) + C415*( BGUSI2(6) + BGUSI2(4) )
     +          + BGUSI2(1)*C15
      NJ2=ITRI(6,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1) + C815*BGUSI1(6) + C415*( BGUSI1(4) + BGUSI1(5) )
     +          + BGUSI1(2)*C15
      SM(NJ2)=SM(NJ2) + C815*BGUSI2(6) + C415*( BGUSI2(4) + BGUSI2(5) )
     +          + BGUSI2(2)*C15
C
  170 CONTINUE
C
C     ELEMENTS QUADRANGULAIRES DROITS
C
      NT2=0
  200 IF (NBQUAD.EQ.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 270 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )    ET  DU DETERMINANT
C
      DO 201 K=1,9
      DF11(K)=0.0D0
      DF12(K)=0.0D0
      DF21(K)=0.0D0
      DF22(K)=0.0D0
  201 CONTINUE
C
      DO 203 I=1,4
         NI1=IQUA(I,NT)
         NI1=J21(NI1)
         XX=X(NI1)
         YY=Y(NI1)
         DO 204 K=1,9
           DF11(K) = DF11(K) + DRCHA(2,I,K) * YY
           DF21(K) = DF21(K) - DRCHA(2,I,K) * XX
           DF12(K) = DF12(K) - DRCHA(1,I,K) * YY
           DF22(K) = DF22(K) + DRCHA(1,I,K) * XX
  204   CONTINUE
  203 CONTINUE
C
C     CALCUL DE : P(SI)
C
      DO 240 K=1,9
C
C     VALEURS D'U AU POINT D'INTEGRATION K
C
      PS1=0.0
      PS2=0.0
      UK1=0.0
      UK2=0.0
      DO 251 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      PS1=PS1+SI(NJ1)*SCHA(J,K)
      PS2=PS2+SI(NJ2)*SCHA(J,K)
      UK1=UK1+U(NJ1)*SCHA(J,K)
      UK2=UK2+U(NJ2)*SCHA(J,K)
  251 CONTINUE
      PS1=PS1*2.0*POIDS(K)
      PS2=PS2*2.0*POIDS(K)
C
C     DERIVEES D'U ET SI AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2X=0.
      DU1Y=0.
      DU2Y=0.
      DO 220 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      UGB=UK1*GRAD(J,1)+UK2*GRAD(J,2)
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1)+PS1*UGB
      SM(NJ2)=SM(NJ2)+PS2*UGB
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*GRAD(J,1)
      DU2X=DU2X+U2*GRAD(J,1)
      DU1Y=DU1Y+U1*GRAD(J,2)
      DU2Y=DU2Y+U2*GRAD(J,2)
  220 CONTINUE
      DO 239 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=(PS1*DU1X+PS2*DU2X)*SCHA(J,K)
      SM(NJ2)=(PS1*DU1Y+PS2*DU2Y)*SCHA(J,K)
  239 CONTINUE
  240 CONTINUE
C
  270 CONTINUE
C
  300 IF (NBQUAC.EQ.0) GO TO 400
      NT1=NT2+1
      NT2=NT2+NBQUAC
      DO 370 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )    ET  DU DETERMINANT
C
      DO 301 K=1,9
      DF11(K)=0.0D0
      DF12(K)=0.0D0
      DF21(K)=0.0D0
      DF22(K)=0.0D0
  301 CONTINUE
C
      DO 303 I=1,8
         NI1=IQUA(I,NT)
         NI1=J21(NI1)
         XX=X(NI1)
         YY=Y(NI1)
         DO 304 K=1,9
           DF11(K) = DF11(K) + DSCHA(2,I,K) * YY
           DF21(K) = DF21(K) - DSCHA(2,I,K) * XX
           DF12(K) = DF12(K) - DSCHA(1,I,K) * YY
           DF22(K) = DF22(K) + DSCHA(1,I,K) * XX
  304   CONTINUE
  303 CONTINUE
C
C     CALCUL DE : P(SI)
C
      DO 340 K=1,9
C
C     VALEURS D'U AU POINT D'INTEGRATION K
C
      PS1=0.0
      PS2=0.0
      UK1=0.0
      UK2=0.0
      DO 351 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      PS1=PS1+SI(NJ1)*SCHA(J,K)
      PS2=PS2+SI(NJ2)*SCHA(J,K)
      UK1=UK1+U(NJ1)*SCHA(J,K)
      UK2=UK2+U(NJ2)*SCHA(J,K)
  351 CONTINUE
      PS1=PS1*2.0*POIDS(K)
      PS2=PS2*2.0*POIDS(K)
C
C     DERIVEES D'U ET SI AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2X=0.
      DU1Y=0.
      DU2Y=0.
      DO 320 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      UGB=UK1*GRAD(J,1)+UK2*GRAD(J,2)
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=SM(NJ1)+PS1*UGB
      SM(NJ2)=SM(NJ2)+PS2*UGB
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*GRAD(J,1)
      DU2X=DU2X+U2*GRAD(J,1)
      DU1Y=DU1Y+U1*GRAD(J,2)
      DU2Y=DU2Y+U2*GRAD(J,2)
  320 CONTINUE
      DO 339 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      SM(NJ1)=(PS1*DU1X+PS2*DU2X)*SCHA(J,K)
      SM(NJ2)=(PS1*DU1Y+PS2*DU2Y)*SCHA(J,K)
  339 CONTINUE
  340 CONTINUE
C
  370 CONTINUE
C
  400 CONTINUE
C
C     ZERO AU DEHORS DE LA BASE
C
      DO 880 J=1,NSTU2
      NJ1=(J+1)/2
      IF(JBU(NJ1).LE.0) SM(J)=0.
  880 CONTINUE
      END
