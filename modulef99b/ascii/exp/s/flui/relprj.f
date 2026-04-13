      SUBROUTINE RELPRJ(IUW,U,NP1,A,IND,CSI,NBAND,NUMIT,NP,H,OM)
C  **************************************************************
C              SUBROUTINE RELPRJ
C
C  BUT: RESOLUTION D UN SYSTEME DE COMPLEMENTARITE. METHODE DE
C  ---  RELAXATION PAR PROJECTION. (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DOUBLE PRECISION A,CSI,COEFF,CC
      DIMENSION IUW(*),U(*),A(NP,*),IND(NP,*),CSI(*)
      EPS=1.E-3
      OM1=1.-OM
      DO 5 IT=1,NUMIT
      ERR=0.
      QUO=0.
      DO 4 I=1,NP1
      J=IUW(I)
      AUS=U(J)
      U(J)=CSI(I)
      COEFF=A(J,1)
      DO 2 L=2,NBAND
      K=IND(J,L)
      IF(K.EQ.0) GO TO 3
      U(J)=U(J)-A(J,L)*U(K)
    2 CONTINUE
    3 U(J)=U(J)/COEFF
      U(J)=OM*U(J)+OM1*AUS
C      PROIEZIONE
C      ----------
      IF(U(J).LT.0.) U(J)=0.
      ERR=ERR+(U(J)-AUS)*(U(J)-AUS)
      QUO=QUO+U(J)*U(J)
    4 CONTINUE
      ERR=SQRT(ERR/QUO)
      IF(ERR.LE.EPS) GO TO 6
    5 CONTINUE
    6 CONTINUE
      DO 8 I=1,NP
    8 IF(U(I).LE.1.E-6) U(I)=0.
      END
