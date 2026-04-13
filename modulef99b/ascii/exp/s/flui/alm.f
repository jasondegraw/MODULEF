      SUBROUTINE ALM(NE,NOP5,COOR,A,IND,NBAND,NP,IUW,SUPP,INDE,E,
     +              EFFE,H,PERM,IFRO)
C  ************************************************************
C              SUBROUTINE ALM
C
C  BUT: CONSTRUCTION DES MATRICES ET DU SECOND MEMBRE
C  ---  POUR LE MODULE DAMIAN
C  ************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  ************************************************************
      DIMENSION NOP5(*),A(NP,*),IND(NP,*),E(NP,*),INDE(NP,*),EFFE(*)
     +                 ,X(3),Y(3),IAFF(3),AE(3,3),COOR(*),DY(3),
     +                 IUW(*),SUPP(*),PERM(*),IFRO(*)
      DOUBLE PRECISION SUPP,AA3,AE,DY,X,Y,A,E,AMAX,TOL,DIFF,XUW,
     +                 EFFE,SE
      TOL=1.D-6
      NPP=NP
      DO 4 I=1,NP
      SUPP(I)=0.D0
      IUW(I)=0
      DO 3 L=1,NBAND
      A(I,L)=0.D0
      E(I,L)=0.D0
      INDE(I,L)=0
    3 IND(I,L)=0
      INDE(I,1)=I
    4 IND(I,1)=I
      IA=0
      DO 2 IE=1,NE
      NMAE=NOP5(IA+2)
      NDSD=NOP5(IA+3)
      COEF=PERM(NDSD)
      DO 1 J=1,3
      IAFF(J)=NOP5(IA+4+J)
      I=IAFF(J)
      X(J)=DBLE(COOR(2*I-1))
      Y(J)=DBLE(COOR(2*I))
    1 CONTINUE
      IA=IA+7+NMAE
      CALL ALEM(X,Y,AA3,AE,DY,COEF)
      CALL AMATA(AE,A,IND,IAFF,NBAND,NPP)
      DO 20 J=1,3
      I=IAFF(J)
   20 SUPP(I)=SUPP(I)+AA3
      IMAX=1
      J1=2
      J2=3
      AMAX=Y(1)
      DIFF=Y(2)-AMAX
      IF(DIFF.LE.TOL) GO TO 17
      AMAX=Y(2)
      IMAX=2
      J1=1
      J2=3
   17 DIFF=Y(3)-AMAX
      IF(DIFF.LE.TOL) GO TO 18
C      AMAX=Y(3)
      IMAX=3
      J1=1
      J2=2
   18 XUW=(X(J2)-X(IMAX))*(X(J1)-X(IMAX))
      IF(XUW.GT.TOL) GO TO 2
      I=IAFF(IMAX)
      IF(IUW(I).NE.0) GO TO 2
      IUW(I)=IE
      E(I,1)=DY(IMAX)
      JJ=IAFF(J1)
      JK=IAFF(J2)
      DO 21 L=2,NBAND
      K=INDE(JJ,L)
      IF(K.NE.0) GO TO 21
      INDE(JJ,L)=I
      E(JJ,L)=DY(J1)
      GO TO 22
   21 CONTINUE
   22 CONTINUE
      DO 23 L=2,NBAND
      K=INDE(JK,L)
      IF(K.NE.0) GO TO 23
      INDE(JK,L)=I
      E(JK,L)=DY(J2)
      GO TO 2
   23 CONTINUE
    2 CONTINUE
      DO 24 L=1,NBAND
      DO 25 I=1,NP
      J=INDE(I,L)
   25 IF(J.NE.0) E(I,L)=E(I,L)*SUPP(J)
   24 CONTINUE
      H=0.
      DO 26 I=1,NP
      II=1
      S=E(I,1)
      H=H+SUPP(I)
      DO 27 L=2,NBAND
      IF(INDE(I,L).EQ.0) GO TO 6
      II=II+1
      S=S+E(I,L)
   27 CONTINUE
    6 EFFE(I)=S
      INDE(I,NBAND)=II
   26 CONTINUE
      RNE=FLOAT(NE)
      H=H/SQRT(RNE)
      DO 30 I=1,NP
      IF(E(I,1).GT.1.D-6) GO TO 30
      IF(IFRO(I).EQ.3.OR.IFRO(I).EQ.1) E(I,1)=0.D0
   30 CONTINUE
      END
