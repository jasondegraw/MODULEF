      SUBROUTINE ASSMUV(U,U1,VAR,NSU,X,Y,J21,ITRI,IQUA)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     PROCEDURE CHARGEE DE CALCULER LA CONTRIBUTION AU SECOND MEMBRE
C     DU TERME :
C                  2 * ALPHA * INTEGRALE( U , V )
C
C                  U  EST CONNU
C
C EN SORTIE  U1 = U1 (VALEUR D'ENTREE )  +  CONTRIBUTION
C
C ----------------------------------------------------------------------
      DOUBLE PRECISION U(*),U1(*),CI1,CI2,COIP,ANU,AK2,AK3,ALPHA,EPS,
     +DELTA(9),DF11(9),DF12(9),DF22(9),DF21(9),
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,C,
     +VAR(2,*),CI,CJ,CK,SUR2,COE1,COE2,U11,U22,AUX
      DIMENSION NSU(6,*),X(*),Y(*),J21(*),ITRI(6,*),IQUA(8,*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
      COMMON/NSC112/ LL(6,6)
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
C
C     INITIALISATION
C
C        BOUCLE SUR LES ELEMENTS TRIANGULAIRES DROITS
C
      NT2=0
      IF (NBTRID.EQ.0) GO TO 100
      COE1=ALPHA*0.225
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 90 NT=NT1,NT2
      SUR2=VAR(2,NT)
      COE2=SUR2*COE1
C
C
      U11=0.
      U22=0.
      DO 70 J=1,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      U11=U11+U(NJ1)*CJ(J)
      U22=U22+U(NJ2)*CJ(J)
   70 CONTINUE
      U11=U11*COE2
      U22=U22*COE2
      DO 80 J=1,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      AUX=CI(J)*SUR2
      U1(NJ1)=U1(NJ1)+AUX*U(NJ1)+U11*CJ(J)
      U1(NJ2)=U1(NJ2)+AUX*U(NJ2)+U22*CJ(J)
   80 CONTINUE
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
   90 CONTINUE
C
  100 IF (NBTRIC.EQ.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      DO 190 NT=NT1,NT2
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
      Y21  = (Y(NJ2))-(Y(NJ1))
      Y31  = (Y(NJ3))-(Y(NJ1))
      Y41  = (Y(NJ4))-(Y(NJ1))
      Y42  = (Y(NJ4))-(Y(NJ2))
      Y54  = (Y(NJ5))-(Y(NJ4))
      Y61  = (Y(NJ6))-(Y(NJ1))
      Y63  = (Y(NJ6))-(Y(NJ3))
      Y65  = (Y(NJ6))-(Y(NJ5))
C
      DELTA(1)=((3.00*X41+X42)*(Y63+3.00*Y61)-(X63+3.00*X61)*
     +         (3.00*Y41+Y42))*ALPHA
      DELTA(2)=( -(X41+3.00*X42)*(4.00*Y54-Y31)+(4.00*X54-X31)*
     +            (Y41+3.00*Y42))*ALPHA
      DELTA(3)=((X21+4.00*X65)*(3.00*Y63+Y61)-(3.00*X63+X61)*
     +          (Y21+4.00*Y65))*ALPHA
      DELTA(4)=( X21*(2.00*Y54+Y61+Y63)-(2.00*X54+X61+X63)*Y21)*ALPHA
      DELTA(5)=(-(2.00*X65+X41+X42)*(2.00*Y54-Y61-Y63)+
     +           (2.00*Y65+Y41+Y42)*(2.00*X54-X61-X63))*ALPHA
      DELTA(6)=(-(2.00*X65-X41-X42)*Y31+X31*(2.00*Y65-Y41-Y42))*ALPHA
C
C
      DO 180 J=1,6
      NJ2=ITRI(J,NT)*2
      NJ1=NJ2-1
      DO 181 I=1,6
      NI2=ITRI(I,NT)*2
      NI1=NI2-1
      L=LL(I,J)
      DO 182 K=1,6
      U1(NJ1)=U1(NJ1)+C(K,L)*DELTA(K)*U(NI1)
      U1(NJ2)=U1(NJ2)+C(K,L)*DELTA(K)*U(NI2)
  182 CONTINUE
  181 CONTINUE
  180 CONTINUE
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  190 CONTINUE
C
C     ELEMENTS QUADRANGULAIRES DROITS
C
      NT2=0
  200 IF (NBQUAD.EQ.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 290 NT=NT1,NT2
C C                     -1
C C    CALCUL DE  ( DF )    ET  DU DETERMINANT
C C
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
C C
      DO 206 K=1,9
        DELTA(K) = (DF11(K) * DF22(K) - DF12(K) * DF21(K))*ALPHA
     +   *POIDS(K)
  206 CONTINUE
C C
C
C
C
      DO 280 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      DO 281 I=1,8
      NI2=IQUA(I,NT)*2
      NI1=NI2-1
      DO 282 K=1,9
      U1(NJ1)=U1(NJ1)-SCHA(I,K)*SCHA(J,K)*DELTA(K)*U(NI1)
      U1(NJ2)=U1(NJ2)-SCHA(I,K)*SCHA(J,K)*DELTA(K)*U(NI2)
  282 CONTINUE
  281 CONTINUE
  280 CONTINUE
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  290 CONTINUE
C
  300 IF (NBQUAC.EQ.0) GO TO 400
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
        DELTA(K) = (DF11(K) * DF22(K) - DF12(K) * DF21(K))*ALPHA
     +   *POIDS(K)
  306 CONTINUE
C
C
      DO 380 J=1,8
      NJ2=IQUA(J,NT)*2
      NJ1=NJ2-1
      DO 381 I=1,8
      NI2=IQUA(I,NT)*2
      NI1=NI2-1
      DO 382 K=1,9
      U1(NJ1)=U1(NJ1)-SCHA(I,K)*SCHA(J,K)*DELTA(K)*U(NI1)
      U1(NJ2)=U1(NJ2)-SCHA(I,K)*SCHA(J,K)*DELTA(K)*U(NI2)
  382 CONTINUE
  381 CONTINUE
  380 CONTINUE
C
C     FIN DE L'INTEGRATION DANS OMEGA
C
  390 CONTINUE
C
  400 CONTINUE
C
      END
