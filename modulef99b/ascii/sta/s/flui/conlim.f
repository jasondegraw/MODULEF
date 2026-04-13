      SUBROUTINE CONLIM(IDEN,J21,ITRI,IQUA,X,Y,Z,FCONL)
C   CALCUL DE LA CONDITION AUX LIMITES
C
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
      EXTERNAL FCONL
      DOUBLE PRECISION  Z(*),Z2,Z1
      DIMENSION IDEN(*),ITRI(6,*),X(*),Y(*),J21(*),IQUA(8,*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NELEM,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
C
C
      DO 2 I=1,NSTU2
      Z(I)=0.
    2 CONTINUE
C
C     TRIANGLES
C
      N2=0
      IF (NBTRID.EQ.0) GO TO 21
      N2=NBTRID+N2
      N1=N2-NBTRIR+1
      DO 10 NE=N1,N2
C
      DO 5 J=1,3
      NO2=ITRI(J,NE)
      NO=J21(NO2)
      XX=X(NO)
      YY=Y(NO)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
    5 CONTINUE
C
      DO 6 J=4,6
      J1=J-3
      J2=J-2
      IF(J.EQ.6) J2=1
      NS1=ITRI(J1,NE)
      NS2=ITRI(J2,NE)
      NS1=J21(NS1)
      NS2=J21(NS2)
      XX=(X(NS1)+X(NS2))/2.
      YY=(Y(NS1)+Y(NS2))/2.
      NO2=ITRI(J,NE)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
    6 CONTINUE
C
    9 CONTINUE
   10 CONTINUE
C
C    TRIANGLE COURBE
C
   21 CONTINUE
      IF (NBTRIC.EQ.0) GO TO 31
      N1=N2+1
      N2=N2+NBTRIC
      DO 20 NE=N1,N2
      DO 25 J=1,6
      NO2=ITRI(J,NE)
      NO=J21(NO2)
      XX=X(NO)
      YY=Y(NO)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
   25 CONTINUE
   20 CONTINUE
C
C
C QUADRANGLE DROIT
C
   31 N2=0
      IF (NBQUAD.EQ.0) GO TO 41
      N2=NBQUAD
      N1=N2-NBQUAR+1
      DO 30 NE=N1,N2
C
      DO 35 J=1,4
      NO2=IQUA(J,NE)
      NO=J21(NO2)
      XX=X(NO)
      YY=Y(NO)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
   35 CONTINUE
C
      DO 36 J=1,4
      J1=J
      J2=J+1
      IF(J.EQ.4) J2=1
      NS1=IQUA(J1,NE)
      NS2=IQUA(J2,NE)
      NS1=J21(NS1)
      NS2=J21(NS2)
      XX=(X(NS1)+X(NS2))/2.
      YY=(Y(NS1)+Y(NS2))/2.
      NO2=IQUA(J+4,NE)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
   36 CONTINUE
C
   39 CONTINUE
   30 CONTINUE
C
C    QUADRANGLE COURBE
C
   41 CONTINUE
      IF (NBQUAC.EQ.0) GO TO 51
      N1=N2+1
      N2=N2+NBQUAC
      DO 40 NE=N1,N2
      DO 45 J=1,8
      NO2=IQUA(J,NE)
      NO=J21(NO2)
      XX=X(NO)
      YY=Y(NO)
      NRF=IDEN(NO2)
      NRF1 = NRF-1
      CALL FCONL(Z1,Z2,XX,YY,NRF1)
      NO2=2*NO2
      Z(NO2)=Z2
      Z(NO2-1)=Z1
   45 CONTINUE
   40 CONTINUE
C
C
C
   51 CONTINUE
C
      END
