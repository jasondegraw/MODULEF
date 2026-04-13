      SUBROUTINE TRACO(X,Y,PSJT,VAL,NEQUI,Z)
C                      S.P. TRACO
C                      ---------
C
C BUT DU S.P. :
C ------------
C     TRACE DE LIGNES  DE NIVEAU  ,
C     SUR UN TRIANGLE .
C PARAMETRES D'ENTREE :
C --------------------
C     X ET Y =TABLEAUX (X(3),Y(3))=COORDONNEES DES SOMMETS DU TRIANGLE.
C     PSJT=VALEURS DE LA FONCTION AUX 3 SOMMETS DU TRIANGLE .
C     NEQUI=NOMBRE DE LIGNES DE NIVEAU A TRACER .
C     VAL=TABLEAU DE DIMENSION(NEQUI)=VALEURS DES LIGNES DE NIVEAU.
C     Z=TEST DE TOLERANCE(PAR EX. Z=1.E-15):
C     DEUX POINTS SONT CONSIDERES COMME APPARTENANT A LA MEME LIGNE DE
C     NIVEAU SI LA DIFFERENCE DE LA FONCTION ENTRE CES 2 POINTS EST PLUS
C     PETITE QUE Z .
C
C REMARQUE :
C ---------
C     ATTENTION : IL FAUT AVOIR APPELE IBENA,PNUMA,ECHEL,ETC.., AVANT
C     CALL TRACO
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FRANCOIS THOMASSET . LABORIA . FEVRIER 1979 .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION X(*),Y(*),PSJT(*),VAL(*)
      DIMENSION IP(3)
      DATA IP/2,3,1/
      VALMIN=VAL(1)
      VALMAX=VAL(NEQUI)
      PMIN=+1.E37
      PMAX=-1.E37
      K=0
    1 K=K+1
      PK=PSJT(K)
      IF(PK.GT.PMAX) PMAX=PK
      IF(PK.LT.PMIN) PMIN=PK
      IF(K.LT.3) GO TO 1
      IF(PMAX.LT.VALMIN.OR.PMIN.GT.VALMAX.OR.PMIN.EQ.PMAX)RETURN
      N=0
    2 N=N+1
      VALN=VAL(N)
      IF(VALN.GT.PMAX.OR.VALN.LT.PMIN) GO TO 13
      IF(ABS(VALN-PMIN).GT.Z.AND.ABS(VALN-PMAX).GT.Z) GO TO 7
      L=0
      DO 6 K = 1 , 3
      IF(ABS(VALN-PSJT(K)).GT.Z)GO TO 6
      L=L+1
      GO TO (3,4,5),L
    3 L1=K
      GO TO 6
    4 L2=K
      GO TO 6
    5 CONTINUE
    6 CONTINUE
      IF(L.NE.2) GO TO 13
   17 XX=X(L1)
      YY=Y(L1)
      CALL TRAS(XX,YY,0)
      XX=X(L2)
      YY=Y(L2)
      CALL TRAS(XX,YY,1)
      GO TO 13
    7 K=0
      L=0
    8 K=K+1
      K1=K
      K2=IP(K1)
      P1=PSJT(K1)
      P2=PSJT(K2)
      IF(ABS(VALN-P1).GT.Z) GO TO 10
      XX=X(K1)
      YY=Y(K1)
      IF(L.NE.0) GO TO 9
      L=L+1
      CALL TRAS(XX,YY,0)
      GO TO 12
    9 CONTINUE
C      L=L+1
      CALL TRAS(XX,YY,1)
      GO TO 13
   10 IF(ABS(VALN-P2).LT.Z) GO TO 12
      PP=P2-P1
      IF(PP)14,12,15
   14 PP=P2
      P2=P1
      P1=PP
      PP=P2-P1
      KK=K2
      K2=K1
      K1=KK
   15 IF(VALN.GT.P2.OR.VALN.LT.P1) GO TO 12
      IF(PP.GT.Z) GO TO 16
      L1=K1
      L2=K2
      GO TO 17
   16 S=(VALN-P1)/PP
      XX=X(K1)+S*(X(K2)-X(K1))
      YY=Y(K1)+S*(Y(K2)-Y(K1))
      IF(L.NE.0) GO TO 11
      L=L+1
      CALL TRAS(XX,YY,0)
      GO TO 12
   11 CONTINUE
C      L=L+1
      CALL TRAS(XX,YY,1)
      GO TO 13
   12 IF(K.LT.3) GO TO 8
   13 IF(N.LT.NEQUI) GO TO 2
      END
