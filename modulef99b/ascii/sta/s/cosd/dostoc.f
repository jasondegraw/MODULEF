           SUBROUTINE DOSTOC(XM,NSTO,CST0,CST1,NPOI,IAC,XX,YY,ZZ,X,Y,Z,
     +IFR,NARE,I)
C **********************************************************************
C
C       DOSTOC
C **********************************************************************
C SOUS PROGRAMME APPELE PAR LES SOUS PROGRAMMES DOPR3' '
C **********************************************************************
C PROGRAMMEUR : D LEROY INRIA 954 90 20
C **********************************************************************
C
       REAL LP4,LP5
       DIMENSION NSTO(*),CST0(*),CST1(*),XM(*)
C
        EPS=1.E-4
        L=NSTO(1)
        IF(L.EQ.0) GO TO 50
C COMPARAISON AVEC CEUX DEJA STOCKER
C ----------------------------------
         DO 10 J=1,L
          ICOMPT=NSTO(2*J)
          IF(ICOMPT.EQ.2) GO TO 10
C
          IF(ABS(XX-CST0(3*J-2)).LT.EPS.
     +    AND.ABS(YY-CST0(3*J-1)).LT.EPS.
     +    AND.ABS(ZZ-CST0(3*J)).LE.EPS) GO TO 20
   10     CONTINUE
C POINT NON ENCORE STOCKE
   50   L2=3*L
        L1=2*L
        NSTO(L1+2)=1
        NSTO(L1+3)=IAC
        L=L+1
        NSTO(1)=L
        CST0(L2+1)=XX
        CST0(L2+2)=YY
        CST0(L2+3)=ZZ
        CST1(L2+1)=X
        CST1(L2+2)=Y
        CST1(L2+3)=Z
        GO TO 100
C  CALCUL DE LA BISSECTRICE
   20   XX4=CST1(3*J-2)
        YY4=CST1(3*J-1)
        ZZ4=CST1(3*J)
        LP4=(XX4-XX)*(XX4-XX)+(YY4-YY)*(YY4-YY)+(ZZ4-ZZ)*(ZZ4-ZZ)
        LP4=SQRT(LP4)
        LP5=SQRT((X-XX)*(X-XX)+(Y-YY)*(Y-YY)+(Z-ZZ)*(Z-ZZ))
         IF(LP4.LE.EPS.OR.LP5.LE.EPS) GO TO 110
        VLP4=1./LP4
        VLP5=1./LP5
C
        A=((XX4-XX)*VLP4-(X-XX)*VLP5)
        B=((YY4-YY)*VLP4-(Y-YY)*VLP5)
        C=((ZZ4-ZZ)*VLP4-(Z-ZZ)*VLP5)
C
        IF(ABS(A).LE.EPS.OR.ABS(B).LE.EPS.OR.ABS(C).LE.EPS) GO TO 30
        A=1./A
        B=-2./B
        C=1./C
         GO TO 31
C
   30   IF(ABS(A).GE.EPS) GO TO 32
        IF(ABS(B) .GE.EPS) GO TO 34
        IF(ABS(C).LE.EPS) GO TO 112
        C=0
        A=(XX4-XX)*VLP4
        B=(YY4-YY)*VLP4
        GO TO 31
C
   32   IF(ABS(B) .GE.EPS) GO TO 33
        IF(ABS(C).GE.EPS) GO TO 36
        A=0
        B=(YY4-YY)*VLP4
        C=(ZZ4-ZZ)*VLP4
         GO TO 31
C
   33   A=1./A
        B=-1./B
         GO TO 31
C
   34   IF(ABS(C).GE.EPS) GO TO 35
        B=0
        A=(XX4-XX)*VLP4
        C=(ZZ4-ZZ)*VLP4
         GO TO 31
C
   35   B=1./B
        C=-1./C
         GO TO 31
C
   36   A=1./A
        C=-1./C
   31    CONTINUE
        DIST=SQRT((XX4-X)*(XX4-X)+(YY4-Y)*(YY4-Y)+(ZZ4-Z)*(ZZ4-Z))
        CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,IFR,NARE,I)
  112   NSTO(2*J)=2
        IAC1=NSTO(2*J+1)
        XM(IAC1)=X
        XM(IAC1+1)=Y
        XM(IAC1+2)=Z
        XM(IAC)=X
        XM(IAC+1)=Y
        XM(IAC+2)=Z
        CST1(3*J-2)=X
        CST1(3*J-1)=Y
        CST1(3*J)=Z
  100   CONTINUE
  110   RETURN
        END
