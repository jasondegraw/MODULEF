      SUBROUTINE STIDUP(U,P,J21,ITRI,IQUA,AJAI,VAR,NSU,X,Y)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  -  INRIA
C               C. BOURGOIN  -  STAGE  SNCF
C ----------------------------------------------------------------------
C
C     CALCUL INTEGRALE(  DIV(U) .  BASE DES PRESSION )
C
C     EN ENTREE  :
C              U   VECTEUR VITESSE
C
C     EN SORTIE  :
C              P   VECTEUR PRESSION
C                  CONTIENT    INT(  DIV(U) .  BASE DES PRESSION )
C
C
      DOUBLE PRECISION U(*),P(*),VAR(2,*),AJAI(2,2,*),CI,
     +CI1,CI2,COIP,CJ,CK,DETA,COE1,DU1X,DU2Y,DBX,DBY,U1,U2,CONT,
     +DF11(9),DF12(9),DF21(9),DF22(9),
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,C
       DIMENSION NSU(6,*),J21(*),ITRI(6,*),IQUA(8,*),X(*),Y(*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
C
C     INITIALISATIONS
C
      DO 10 I=1,NSTP
      P(I)=0.
   10 CONTINUE
C
C     CONTRIBUTION DE : (DIV(U),BASE)
C     TRIANGLES DROIT
C
      NT2=0
      IF (NBTRID.EQ.0) GO TO 100
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 40 NT=NT1,NT2
      DETA=VAR(1,NT)
      COE1=DETA/2.
      DO 30 K=1,3
C
C     DIVERGENCE D'U AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2Y=0.
      DO 20 J=1,6
      DBX=AJAI(1,1,NT)*CI1(K,J)+AJAI(1,2,NT)*CI2(K,J)
      DBY=AJAI(2,1,NT)*CI1(K,J)+AJAI(2,2,NT)*CI2(K,J)
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*DBX
      DU2Y=DU2Y+U2*DBY
   20 CONTINUE
C
C     CONTRIBUTION
C
      CONT=COE1*(DU1X+DU2Y)
      NJ1=ITRI(K,NT)
      NJ1=J21(NJ1)
      NJ2=ITRI(K+1,NT)
      IF(K.EQ.3) NJ2=ITRI(1,NT)
      NJ2=J21(NJ2)
      P(NJ1)=P(NJ1)+CONT
      P(NJ2)=P(NJ2)+CONT
   30 CONTINUE
C
C     FIN DE L'INTEGRATION
   40 CONTINUE
C
C TRIANGLES COURBES
C
  100 IF (NBTRIC.EQ.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      COE1=1.0/12.0
      DO 140 NT=NT1,NT2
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
      DF11(1) = 2.00*Y54+Y61+Y63
      DF11(2) = 2.00*Y54-Y61-Y63
      DF11(3) = Y31
C
      DF12(1) = -Y21
      DF12(2) =  2.00*Y65+Y41+Y42
      DF12(3) = (2.00*Y65-Y41-Y42)
C
      DF21(1) = -(2.00*X54+X61+X63)
      DF21(2) = -(2.00*X54-X61-X63)
      DF21(3) = -X31
C
      DF22(1) = X21
      DF22(2) = -(2.00*X65+X41+X42)
      DF22(3) = -(2.00*X65-X41-X42)
C
      DO 130 K=1,3
C
C     DIVERGENCE D'U AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2Y=0.
      DO 120 J=1,6
      DBX=DF11(K)*CI1(K,J)+DF12(K)*CI2(K,J)
      DBY=DF21(K)*CI1(K,J)+DF22(K)*CI2(K,J)
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*DBX
      DU2Y=DU2Y+U2*DBY
  120 CONTINUE
C
C     CONTRIBUTION
C
      CONT=COE1*(DU1X+DU2Y)
      NJ1=ITRI(K,NT)
      NJ1=J21(NJ1)
      NJ2=ITRI(K+1,NT)
      IF(K.EQ.3) NJ2=ITRI(1,NT)
      NJ2=J21(NJ2)
      P(NJ1)=P(NJ1)+CONT
      P(NJ2)=P(NJ2)+CONT
  130 CONTINUE
C
C     FIN DE L'INTEGRATION
C
  140 CONTINUE
C
C
      NT2=0
  200 IF (NBQUAD.EQ.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 240 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )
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
C
      DO 230 K=1,9
C
C     DIVERGENCE D'U AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2Y=0.
      DO 220 J=1,8
      DBX=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      DBY=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*DBX
      DU2Y=DU2Y+U2*DBY
  220 CONTINUE
C
C     CONTRIBUTION
C
      CONT=POIDS(K)*(DU1X+DU2Y)
      DO 225 I=1,4
      NJ1=IQUA(I,NT)
      NJ1=J21(NJ1)
      P(NJ1)=P(NJ1)+CONT*RCHA(I,K)
  225 CONTINUE
  230 CONTINUE
C
C     FIN DE L'INTEGRATION
C
  240 CONTINUE
C
C
  300 IF (NBQUAC.EQ.0) GO TO 400
      NT1=NT2+1
      NT2=NT2+NBQUAC
      DO 340 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )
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
C
      DO 330 K=1,9
C
C     DIVERGENCE D'U AU POINT D'INTEGRATION K
C
      DU1X=0.
      DU2Y=0.
      DO 320 J=1,8
      DBX=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      DBY=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      U1=U(NJ1)
      U2=U(NJ2)
      DU1X=DU1X+U1*DBX
      DU2Y=DU2Y+U2*DBY
  320 CONTINUE
C
C     CONTRIBUTION
C
      CONT=POIDS(K)*(DU1X+DU2Y)
      DO 325 I=1,4
      NJ1=IQUA(I,NT)
      NJ1=J21(NJ1)
      P(NJ1)=P(NJ1)+CONT*RCHA(I,K)
  325 CONTINUE
  330 CONTINUE
C
C     FIN DE L'INTEGRATION
C
  340 CONTINUE
C
C
  400 CONTINUE
C
C
      END
