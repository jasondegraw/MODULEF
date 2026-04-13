      SUBROUTINE STIPDU(P,U,COEGPV,J21,ITRI,IQUA,JBU,X,Y,UD)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C
C      CALCUL DE :-( GR(P) , (BASE DES VITESSES) )
C
C      EN ENTREE :
C                P   VECTEUR PRESSION
C                U   VECTEUR VITESSE
C
C
C      EN SORTIE :
C               U   VECTEUR VITESSE   CONTIENT
C                      U(INITIAL)  +  INT( GRAD(P) . V )
C                   POUR LES POINTS INTERNE
C                      U(INITIAL)
C                   POUR LES POINTS FRONTALIERS
C
C      VECTEUR DE CALCUL :   UD
C
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION U(*),P(*),UD(*)
      DOUBLE PRECISION DBX,DBY,AL,BE,SUR4,COEGPV,COGPV1,DPX,DPY
      DOUBLE PRECISION DF11(9),DF12(9),DF21(9),DF22(9),
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,C,
     +AAL(3,3),BBE(3,3)
      DIMENSION J21(*),ITRI(6,*),IQUA(8,*),X(*),Y(*),JBU(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
      COMMON/NSC208/AL(3),BE(3),SUR4,NS(3)
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
C
C
C     INITIALISATIONS
C
      COGPV1=COEGPV/6.
      DO 10 I=1,NSTU2
      UD(I)=0.
   10 CONTINUE
C
C     CALCUL DE LA CONTRIBUTION SUR CHAQUE TRIANGLE DROIT
C
      NT2=0
      IF (NBTRID.EQ.0) GO TO 100
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 90 NT=NT1,NT2
      CALL COEFBP(NT,J21,ITRI,X,Y)
C
C
C     VALEUR DE LA PRESSION AUX POINTS D'INTEGRATION
C
      DBX=0.
      DBY=0.
      DO 20 J=1,3
      NJ=NS(J)
      DBX=DBX+P(NJ)*AL(J)
      DBY=DBY+P(NJ)*BE(J)
   20 CONTINUE
      DBX=DBX*COGPV1
      DBY=DBY*COGPV1
C
C     CONTRIBUTION EFFECTIVE
C
      DO 30 J=4,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      UD(NJ1)=UD(NJ1)-DBX
      UD(NJ2)=UD(NJ2)-DBY
   30 CONTINUE
   90 CONTINUE
C
C     CALCUL DE LA CONTRIBUTION SUR CHAQUE TRIANGLE COURBE
C
C
  100 IF (NBTRIC.EQ.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      DO 190 NT=NT1,NT2
C
      N1=ITRI(1,NT)
      N2=ITRI(2,NT)
      N3=ITRI(3,NT)
      N4=ITRI(4,NT)
      N5=ITRI(5,NT)
      N6=ITRI(6,NT)
C
      N1=J21(N1)
      N2=J21(N2)
      N3=J21(N3)
      N4=J21(N4)
      N5=J21(N5)
      N6=J21(N6)
C
      X21  = (X(N2))-(X(N1))
      X31  = (X(N3))-(X(N1))
      X41  = (X(N4))-(X(N1))
      X42  = (X(N4))-(X(N2))
      X54  = (X(N5))-(X(N4))
      X61  = (X(N6))-(X(N1))
      X63  = (X(N6))-(X(N3))
      X65  = (X(N6))-(X(N5))
C
C
      Y21  = (Y(N2))-(Y(N1))
      Y31  = (Y(N3))-(Y(N1))
      Y41  = (Y(N4))-(Y(N1))
      Y42  = (Y(N4))-(Y(N2))
      Y54  = (Y(N5))-(Y(N4))
      Y61  = (Y(N6))-(Y(N1))
      Y63  = (Y(N6))-(Y(N3))
      Y65  = (Y(N6))-(Y(N5))
C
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
      DO 150 I=1,3
         AAL(1,I)=-DF11(I)-DF12(I)
         AAL(2,I)=DF11(I)
         AAL(3,I)=DF12 (I)
         BBE(1,I)=-DF21(I)-DF22(I)
         BBE(2,I)=DF21(I)
         BBE(3,I)=DF22(I)
  150 CONTINUE
C
C
C     VALEUR DE LA PRESSION AUX POINTS D'INTEGRATION
C
C     CONTRIBUTION EFFECTIVE
C
      DO 130 J=1,3
      DBX=0.
      DBY=0.
      DO 120 I=1,3
      NI=ITRI(I,NT)
      NI=J21(NI)
      DBX=DBX+P(NI)*AAL(I,J)
      DBY=DBY+P(NI)*BBE(I,J)
  120 CONTINUE
      DBX=DBX*COGPV1
      DBY=DBY*COGPV1
C
      NJ2=ITRI(J+3,NT)*2
      NJ1=NJ2-1
      UD(NJ1)=UD(NJ1)-DBX
      UD(NJ2)=UD(NJ2)-DBY
  130 CONTINUE
  190 CONTINUE
C
C     QUADRANGLES DROITS
C
      NT2=0
  200 IF (NBQUAD.EQ.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 290 NT=NT1,NT2
C
C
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
C     VALEUR DE LA PRESSION AUX POINTS D'INTEGRATION
C
      DO 230 K=1,9
C
C     GRADIENT DE P  AU POINT D'INTEGRATION K
C
      DPX=0.
      DPY=0.
      DO 220 J=1,4
      DBX=DF11(K)*DRCHA(1,J,K)+DF12(K)*DRCHA(2,J,K)
      DBY=DF21(K)*DRCHA(1,J,K)+DF22(K)*DRCHA(2,J,K)
      NJ1=IQUA(J,NT)
      NJ1=J21(NJ1)
      DPX=DPX+DBX*P(NJ1)
      DPY=DPY+DBY*P(NJ1)
  220 CONTINUE
C
C     CONTRIBUTION
C
      DPX=DPX*COEGPV*POIDS(K)
      DPY=DPY*COEGPV*POIDS(K)
      DO 225 I=1,8
      NJ2=IQUA(I,NT)*2
      NJ1=NJ2-1
      UD(NJ1)=UD(NJ1)-DPX*SCHA(I,K)
      UD(NJ2)=UD(NJ2)-DPY*SCHA(I,K)
  225 CONTINUE
  230 CONTINUE
  290 CONTINUE
C
C
  300 IF (NBQUAC.EQ.0) GO TO 400
      NT1=NT2+1
      NT2=NT2+NBQUAC
      DO 390 NT=NT1,NT2
C
C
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
C     VALEUR DE LA PRESSION AUX POINTS D'INTEGRATION
C
      DO 330 K=1,9
C
C     GRADIENT DE P  AU POINT D'INTEGRATION K
C
      DPX=0.
      DPY=0.
      DO 320 J=1,4
      DBX=DF11(K)*DRCHA(1,J,K)+DF12(K)*DRCHA(2,J,K)
      DBY=DF21(K)*DRCHA(1,J,K)+DF22(K)*DRCHA(2,J,K)
      NJ1=IQUA(J,NT)
      NJ1=J21(NJ1)
      DPX=DPX+DBX*P(NJ1)
      DPY=DPY+DBY*P(NJ1)
  320 CONTINUE
C
C     CONTRIBUTION
C
      DPX=DPX*COEGPV*POIDS(K)
      DPY=DPY*COEGPV*POIDS(K)
      DO 325 I=1,8
      NJ2=IQUA(I,NT)*2
      NJ1=NJ2-1
      UD(NJ1)=UD(NJ1)-DPX*SCHA(I,K)
      UD(NJ2)=UD(NJ2)-DPY*SCHA(I,K)
  325 CONTINUE
  330 CONTINUE
  390 CONTINUE
C
C
C
  400 CONTINUE
C
C     ON AJOUTE EN U , ON MET ZERO SUR GAMMAO
C
      DO 800 J=1,NSTU
      IF(JBU(J).LE.0) GO TO 800
      NJ1=2*J-1
      NJ2=NJ1+1
      U(NJ1)=U(NJ1)+UD(NJ1)
      U(NJ2)=U(NJ2)+UD(NJ2)
  800 CONTINUE
      END
