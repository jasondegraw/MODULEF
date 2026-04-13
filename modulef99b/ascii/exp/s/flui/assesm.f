      SUBROUTINE ASSESM(U,PP,UU,ICOD,COE1,COE2,COE3,AJAI,VAR,NSU,
     +J21,ITRI,IQUA,X,Y)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     ASSEMBLAGE SECOND MEMBRE SELON LA VALEUR DE ICOD
C
C     ICOD  =
C
C       1   :   UU  =  UU  +  COE1 * INTEGRALE( GRAD U , GRAD V )
C
C       2   :   UU  =  UU  +  COE1 * INTEGRALE( GRAD U , GRAD V )
C
C                          +  COE2 * INTEGRALE( ( U GRAD ) U , V )
C
C       3  :    UU  =  UU  +  COE1 * INTEGRALE( GRAD U , GRAD V )
C
C                          +  COE2 * INTEGRALE( ( U GRAD ) U , V )
C
C          ET   PP  =  PP  +  COE3 * INTEGRALE( ( U GRAD ) U , GRAD PHI)
C
C
C
C
      DOUBLE PRECISION U(*),PP(*),UU(*),GRAD(6,2),DBX(6,6),DBY(6,6),
     +AJAI(2,2,*),VAR(2,*),CI1,CI2,COIP,CI,CJ,CK,AL,BE,SUR4,ANU,AK2,
     +AK3,ALPHA,EPS,DETA,SUR2,COE1,COE2,COE3,COE11,COE22,
     +DU1X(9),DU2X(9),DU1Y(9),DU2Y(9),U1,U2,COE33,
     +DF11(9),DF12(9),DF21(9),DF22(9),UGU1(9),UGU2(9),DELTA(9),
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,C10,C60,C15,C815,C415,C
      DIMENSION NSU(6,*),J21(*),ITRI(6,*),IQUA(8,*)
      DIMENSION X(*),Y(*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC208/ AL(3),BE(3),SUR4,NS(3)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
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
      IF (ICOD.EQ.3) COE33=COE3/6.
      C10=COE2/60.D0
      C60=COE2/360.D0
      C15=COE2/90.D0
      C415=4.D0*COE2/90.D0
      C815=2*C415
C
C     RESOLUTION DU PROBLEME DE TYPE STOKES
C
C     CALCUL DU MEMBRE DE DROITE
C
      NT2=0
      IF (NBTRID.LE.0) GO TO 100
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 90 NT=NT1,NT2
C
      DETA=VAR(1,NT)
      COE11=DETA*COE1
      UGU1(1)=0.
      UGU2(1)=0.
C
C
      DO 50 K=1,3
C
C     DERIVEES D'U AU POINT D'INTEGRATION K
C
      DU1X(1)=0.
      DU2X(1)=0.
      DU1Y(1)=0.
      DU2Y(1)=0.
      DO 30 J=1,6
      GRAD(J,1)=AJAI(1,1,NT)*CI1(K,J)+AJAI(1,2,NT)*CI2(K,J)
      GRAD(J,2)=AJAI(2,1,NT)*CI1(K,J)+AJAI(2,2,NT)*CI2(K,J)
      NJ1=NSU(J,NT)
      NJ2=NJ1+1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X(1)=DU1X(1)+U1*GRAD(J,1)
      DU2X(1)=DU2X(1)+U2*GRAD(J,1)
      DU1Y(1)=DU1Y(1)+U1*GRAD(J,2)
      DU2Y(1)=DU2Y(1)+U2*GRAD(J,2)
   30 CONTINUE
C
C     CONTRIBUTION DU TERME : -(1/3)*NU*(D(U),D(V))
C
      DO 40 J=1,6
      NJ1=NSU(J,NT)
      NJ2=NJ1+1
      UU(NJ1)=UU(NJ1)+COE11*(DU1X(1)*GRAD(J,1)+DU1Y(1)*GRAD(J,2))
      UU(NJ2)=UU(NJ2)+COE11*(DU2Y(1)*GRAD(J,2)+DU2X(1)*GRAD(J,1))
   40 CONTINUE
C
C
      IF (ICOD.EQ.1) GO TO 50
C
C      SIGMA DES TERMES : (U*GR)U AU POINT D'INTEGRATION K
C
      NJ1=NSU(K+3,NT)
      NJ2=NJ1+1
      U1=U(NJ1)
      U2=U(NJ2)
      UGU1(1)=UGU1(1) + U1*DU1X(1)+U2*DU1Y(1)
      UGU2(1)=UGU2(1) + U1*DU2X(1)+U2*DU2Y(1)
C
   50 CONTINUE
C
      IF (ICOD.EQ.1) GO TO 90
C
C    TERME   INTEGRALE( ( U GRAD) U , V )
C
      COE22=DETA*COE2/3.
      DO 60 J=1,3
      NJ1=NSU(J+3,NT)
      NJ2=NJ1+1
      UU(NJ1)=UU(NJ1)+UGU1(1)*COE22
      UU(NJ2)=UU(NJ2)+UGU2(1)*COE22
   60 CONTINUE
C
C
      IF (ICOD.EQ.2) GO TO 90
C
C
      CALL COEFBP(NT,J21,ITRI,X,Y)
      DO 70 J=1,3
      NJ1=NS(J)
      PP(NJ1)=PP(NJ1)+(AL(J)*UGU1(1)+BE(J)*UGU2(1))*COE33
   70 CONTINUE
C
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
   90 CONTINUE
C
C
  100 IF (NBTRIC.LE.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      DO 190 NT=NT1,NT2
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
C
      DO 145 K=1,6
C
C     DERIVEES D'U AU POINT D'INTEGRATION K
C
      DU1X(K)=0.
      DU2X(K)=0.
      DU1Y(K)=0.
      DU2Y(K)=0.
      DO 130 J=1,6
      GRAD(J,1)=DF11(K)*DBX(K,J)+DF12(K)*DBY(K,J)
      GRAD(J,2)=DF21(K)*DBX(K,J)+DF22(K)*DBY(K,J)
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X(K)=DU1X(K)+U1*GRAD(J,1)
      DU2X(K)=DU2X(K)+U2*GRAD(J,1)
      DU1Y(K)=DU1Y(K)+U1*GRAD(J,2)
      DU2Y(K)=DU2Y(K)+U2*GRAD(J,2)
  130 CONTINUE
C
C     CONTRIBUTION DU TERME : -(1/3)*NU*(D(U),D(V))
C
      IF (K.LE.3) GO TO 145
      DELTA(K-3)=(DF11(K)*DF22(K)-DF12(K)*DF21(K))*6.0
      DELTA(K-3)=1.0/DELTA(K-3)
      COE11=COE1*DELTA(K-3)
      DO 140 J=1,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1)+COE11*(DU1X(K)*GRAD(J,1)+DU1Y(K)*GRAD(J,2))
      UU(NJ2)=UU(NJ2)+COE11*(DU2Y(K)*GRAD(J,2)+DU2X(K)*GRAD(J,1))
  140 CONTINUE
  145 CONTINUE
C
      IF (ICOD.EQ.1) GO TO 190
C
C     TERME : (U*GR)U AU POINT D'INTEGRATION K
C
      DO 150 K=1,6
C      NJ1=ITRI(K,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      UGU1(K)=U1*DU1X(K)+U2*DU1Y(K)
      UGU2(K)=U1*DU2X(K)+U2*DU2Y(K)
  150 CONTINUE
C
C
C    TERME   INTEGRALE( ( U GRAD) U , V )
C
      NJ2=ITRI(1,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C10*UGU1(1)
     +          - ( UGU1(2) + UGU1(3) )*C60
     +          - UGU1(5)*C15
      UU(NJ2)=UU(NJ2) + C10*UGU2(1)
     +          - ( UGU2(2) + UGU2(3) )*C60
     +          - UGU2(5)*C15
      NJ2=ITRI(2,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C10*UGU1(2)
     +          - ( UGU1(1) + UGU1(3) )*C60
     +          - UGU1(6)*C15
      UU(NJ2)=UU(NJ2) + C10*UGU2(2)
     +          - ( UGU2(1) + UGU2(3) )*C60
     +          - UGU2(6)*C15
      NJ2=ITRI(3,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C10*UGU1(3)
     +          - ( UGU1(1) + UGU1(2) )*C60
     +          - UGU1(4)*C15
      UU(NJ2)=UU(NJ2) + C10*UGU2(3)
     +          - ( UGU2(1) + UGU2(2) )*C60
     +          - UGU2(4)*C15
      NJ2=ITRI(4,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C815*UGU1(4)
     +      + ( UGU1(5) + UGU1(6) )*C415
     +          - UGU1(3)*C15
      UU(NJ2)=UU(NJ2) + C815*UGU2(4)
     +      + C415*( UGU2(5) + UGU2(6) )
     +          - UGU2(3)*C15
      NJ2=ITRI(5,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C815*UGU1(5)
     +      + C415*( UGU1(6) + UGU1(4))
     +      - UGU1(1)*C15
      UU(NJ2)=UU(NJ2) + C815*UGU2(5)
     +      + C415*( UGU2(6) + UGU2(4))
     +      - UGU2(1)*C15
      NJ2=ITRI(6,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + C815*UGU1(6)
     +       + C415*( UGU1(4) + UGU1(5) )
     +       - UGU1(2)*C15
      UU(NJ2)=UU(NJ2) + C815*UGU2(6)
     +       + C415*( UGU2(4) + UGU2(5) )
     +       - UGU2(2)*C15
C
C
      IF (ICOD.EQ.2) GO TO 190
C
C
      DO 181 K=4,6
         COE33=COE3*DELTA(K-3)
         AL(1)= -DF11(K) - DF12(K)
         AL(2)= DF11(K)
         AL(3)= DF12(K)
         BE(1)= -DF21(K) -DF22(K)
         BE(2)= DF21(K)
         BE(3)= DF22(K)
      DO 180 J=1,3
      NJ1=ITRI(J,NT)
      NJ1=J21(NJ1)
      PP(NJ1)=PP(NJ1)+(AL(J)*UGU1(K)+BE(J)*UGU2(K))*COE33
  180 CONTINUE
  181 CONTINUE
C
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  190 CONTINUE
C
C
      NT2=0
  200 IF (NBQUAD.LE.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 290 NT=NT1,NT2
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
      DO 206 K=1,9
        DELTA(K) = POIDS(K) / (DF11(K) * DF22(K) - DF12(K) * DF21(K))
  206 CONTINUE
C
C
C     MATRICES
C
      DO 245 K=1,9
C
C     DERIVEES D'U AU POINT D'INTEGRATION K
      DU1X(K)=0.
      DU2X(K)=0.
      DU1Y(K)=0.
      DU2Y(K)=0.
      DO 240 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X(K)=DU1X(K)+U1*GRAD(J,1)
      DU2X(K)=DU2X(K)+U2*GRAD(J,1)
      DU1Y(K)=DU1Y(K)+U1*GRAD(J,2)
      DU2Y(K)=DU2Y(K)+U2*GRAD(J,2)
  240 CONTINUE
C
C     CONTRIBUTION DU TERME : -(1/3)*NU*(D(U),D(V))
C
      COE11=COE1*DELTA(K)
      DO 241 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1)+COE11*(DU1X(K)*GRAD(J,1)+DU1Y(K)*GRAD(J,2))
      UU(NJ2)=UU(NJ2)+COE11*(DU2Y(K)*GRAD(J,2)+DU2X(K)*GRAD(J,1))
  241 CONTINUE
  245 CONTINUE
C
      IF (ICOD.EQ.1) GO TO 290
C
C     TERME : (U*GR)U AU POINT D'INTEGRATION K
C
      DO 250 K=1,9
      COE22=COE2*POIDS(K)
      U1=0.0
      U2=0.0
      DO 251 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      U1=U1+U(NJ1)*SCHA(J,K)
      U2=U2+U(NJ2)*SCHA(J,K)
  251 CONTINUE
      UGU1(K)=U1*DU1X(K)+U2*DU1Y(K)
      UGU2(K)=U1*DU2X(K)+U2*DU2Y(K)
C
C
C    TERME   INTEGRALE( ( U GRAD) U , V )
C
      DO 260 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + UGU1(K)*SCHA(J,K)*COE22
      UU(NJ2)=UU(NJ2) + UGU2(K)*SCHA(J,K)*COE22
  260 CONTINUE
  250 CONTINUE
C
C
      IF (ICOD.EQ.2) GO TO 290
C
C
      DO 281 K=1,9
      COE33=COE3*DELTA(K)
      DO 280 J=1,4
      AL(1)=DF11(K)*DRCHA(1,J,K)+DF12(K)*DRCHA(2,J,K)
      BE(1)=DF21(K)*DRCHA(1,J,K)+DF22(K)*DRCHA(2,J,K)
      NJ1=IQUA(J,NT)
      NJ1=J21(NJ1)
      PP(NJ1)=PP(NJ1)+(AL(1)*UGU1(K)+BE(1)*UGU2(K))*COE33
  280 CONTINUE
  281 CONTINUE
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  290 CONTINUE
C
  300 IF (NBQUAC.LE.0) GO TO 400
      NT1=NT2+1
      NT2=NT2+NBQUAC
      DO 390 NT=NT1,NT2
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
      DO 306 K=1,9
        DELTA(K) = POIDS(K) / (DF11(K) * DF22(K) - DF12(K) * DF21(K))
  306 CONTINUE
C
C     MATRICES
C
      DO 345 K=1,9
C
C     DERIVEES D'U AU POINT D'INTEGRATION K
      DU1X(K)=0.
      DU2X(K)=0.
      DU1Y(K)=0.
      DU2Y(K)=0.
      DO 340 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X(K)=DU1X(K)+U1*GRAD(J,1)
      DU2X(K)=DU2X(K)+U2*GRAD(J,1)
      DU1Y(K)=DU1Y(K)+U1*GRAD(J,2)
      DU2Y(K)=DU2Y(K)+U2*GRAD(J,2)
  340 CONTINUE
C
C     CONTRIBUTION DU TERME : -(1/3)*NU*(D(U),D(V))
C
      COE11=COE1*DELTA(K)
      DO 341 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1)+COE11*(DU1X(K)*GRAD(J,1)+DU1Y(K)*GRAD(J,2))
      UU(NJ2)=UU(NJ2)+COE11*(DU2Y(K)*GRAD(J,2)+DU2X(K)*GRAD(J,1))
  341 CONTINUE
  345 CONTINUE
C
      IF (ICOD.EQ.1) GO TO 390
C
C     TERME : (U*GR)U AU POINT D'INTEGRATION K
C
      DO 350 K=1,9
      COE22=COE2*POIDS(K)
      U1=0.0
      U2=0.0
      DO 351 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      U1=U1+U(NJ1)*SCHA(J,K)
      U2=U2+U(NJ2)*SCHA(J,K)
  351 CONTINUE
      UGU1(K)=U1*DU1X(K)+U2*DU1Y(K)
      UGU2(K)=U1*DU2X(K)+U2*DU2Y(K)
C
C
C    TERME   INTEGRALE( ( U GRAD) U , V )
C
      DO 360 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      UU(NJ1)=UU(NJ1) + UGU1(K)*SCHA(J,K)*COE22
      UU(NJ2)=UU(NJ2) + UGU2(K)*SCHA(J,K)*COE22
  360 CONTINUE
  350 CONTINUE
C
C
      IF (ICOD.EQ.2) GO TO 390
C
C
      DO 381 K=1,9
      COE33=COE3*DELTA(K)
      DO 380 J=1,4
      AL(1)=DF11(K)*DRCHA(1,J,K)+DF12(K)*DRCHA(2,J,K)
      BE(1)=DF21(K)*DRCHA(1,J,K)+DF22(K)*DRCHA(2,J,K)
      NJ1=IQUA(J,NT)
      NJ1=J21(NJ1)
      PP(NJ1)=PP(NJ1)+(AL(1)*UGU1(K)+BE(1)*UGU2(K))*COE33
  380 CONTINUE
  381 CONTINUE
C
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  390 CONTINUE
C
  400 CONTINUE
C
      END
