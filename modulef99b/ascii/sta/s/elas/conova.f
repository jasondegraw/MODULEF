      SUBROUTINE CONOVA(NOFR,VAX,NCART,NOE,COOR)
C ******************************************************** C
C                                                          C
C               S.P. CONOVA                                C
C               -----------                                C
C ******************************************************** C
C BUT: CONSTRUCTION DES TABLEAUX DE TRAVAIL NOFR, VAX      C
C ---                                                      C
C                                                          C
C PARAMETRES D ENTREE:                                     C
C -------------------                                      C
C    NOE: NBRE DE NOEUDS                                   C
C  NCART: NBRE DE 'CARTES' A LIRE                          C
C   COOR: TABLEAU DES COORDONNEES DES POINTS               C
C                                                          C
C PARAMETRES RESULTATS                                     C
C --------------------                                     C
C   NOFR:NOFR(I)=0 => AU NOEUD I LES AXES NODAUX SONT      C
C                     CHOISIS PAR LE MODULE AXENOD         C
C        NOFR(I)=K => ADRESSE DANS M   DES AXES NODAUX     C
C                     FOURNIS AU NOEUD I PAR L UTILISATEUR C
C                K>0 =>LES DEUX  AXES X1,X2    SONT DONNES C
C                K<0 =>LA SEULE DIRECTION X1 EST DONNEE    C
C    VAX:TABLEAU DES AXES NODAUX A LIRE SUR CARTES         C
C                                                          C
C ******************************************************** C
C PROGRAMMEURS: LUCIA DELLA CROCE-DONATELLA MARINI         C
C               IAN-CNR   PAVIA   MAI 1981             C
C ******************************************************** C
C                                                          C
      DOUBLE PRECISION VAX,XX1,YY1,ZZ1,DL
      DIMENSION NOFR(*),VAX(*),COOR(*),VET(6)
      DO 3 I=1,NOE
    3 NOFR(I)=0
      IA=1
      IM=1
      DO 9 I=1,NCART
      II=IA
C
C  LECTURE DU TYPE DE LA CARTE
C  NTYCAR=1,2
C
      CALL LECTU1(1,NTYCAR)
      GO TO(1,2), NTYCAR
    1 CONTINUE
C
C  NTYCAR=1  SUIVENT: NOEUD1,IOPT1,IOPT2 (3ENTIERS)
C
      CALL LECTU3(1,NOEUD1,IOPT1,IOPT2)
      GO TO(20,30), IOPT1
   20 CONTINUE
      IF(IOPT2-1) 21,22,23
   21 CONTINUE
C
C  IOPT1=1, IOPT2=0  SUIVENT COSX1X, COSX1Y, COSX1Z (3 REELS SIMPLE PREC
C
      NOFR(NOEUD1)=-IM
      IM=IM+6
      CALL LECTUT(2,VET,3)
      DO 26 K=1,3
   26 VAX(IA+K-1)=DBLE(VET(K))
      IA=IA+3
      GO TO 9
   22 CONTINUE
C
C  IOPT1=1, IOPT2=1  SUIVENT COSX1X, COSX1Y, COSX1Z,
C                            COSX2X, COSX2Y, COSX2Z (6 REELS SIMPLE PREC
C
      NOFR(NOEUD1)=IM
      IM=IM+12
      CALL LECTUT(2,VET,6)
      DO 27 K=1,6
   27 VAX(IA+K-1)=DBLE(VET(K))
      IA=IA+6
      GO TO 9
   23 CONTINUE
C
C  IOPT1=1, IOPT2=2  SUIVENT COSX1X, COSX1Y, COSX1Z (3 REELS SIMPLE PREC
C          PUIS   NP1,NP2 (2 ENTIERS)
C
      NOFR(NOEUD1)=IM
      IM=IM+12
   25 CALL LECTUT(2,VET,3)
      DO 28 K=1,3
   28 VAX(IA+K-1)=DBLE(VET(K))
      IA=IA+6
      CALL LECTU2(1,NP1,NP2)
      II=II+3
   24 I1=3*(NP1-1)
      I2=3*(NP2-1)
      XX=COOR(I2+1)-COOR(I1+1)
      YY=COOR(I2+2)-COOR(I1+2)
      ZZ=COOR(I2+3)-COOR(I1+3)
      XX1=DBLE(XX)
      YY1=DBLE(YY)
      ZZ1=DBLE(ZZ)
      VAX(II)=XX1
      VAX(II+1)=YY1
      VAX(II+2)=ZZ1
      GO TO 9
C
   30 CALL LECTU2(1,NP1,NP2)
      IF(IOPT2-1) 31,32,33
C
C     IOPT1=2  IOPT2=0  LA SEULE DIRECTION X1 EST DONNEE
C                       SUIVENT NP1,NP2 (DEUX ENTIERS)
C
   31 NOFR(NOEUD1)=-IM
      IM=IM+6
      IA=IA+3
      GO TO 24
C
C     IOPT1=2  IOPT2=1   SUIVENT NP1,NP2 (DEUX ENTIERS)
C                          PUIS COSX2X,COSX2Y,COSX3Z
   32 NOFR(NOEUD1)=IM
      IM=IM+12
      I1=II+3
      CALL LECTUT (2,VET ,3)
      DO 29 K=1,3
   29 VAX(I1+K-1)=DBLE(VET(K))
      IA=IA+6
      GO TO 24
C
C     IOPT1=2  IOPT2=2   SUIVENT NP1,NP2 (DEUX ENTIERS)
C                        PUIS    NP3,NP4 (DEUX ENTIERS)
C
   33 NOFR(NOEUD1)=IM
      IM=IM+12
      IA=IA+6
   34 I1=3*(NP1-1)
      I2=3*(NP2-1)
      XX=COOR(I2+1)-COOR(I1+1)
      YY=COOR(I2+2)-COOR(I1+2)
      ZZ=COOR(I2+3)-COOR(I1+3)
      XX1=DBLE(XX)
      YY1=DBLE(YY)
      ZZ1=DBLE(ZZ)
      VAX(II)=XX1
      VAX(II+1)=YY1
      VAX(II+2)=ZZ1
      II=II+3
      CALL LECTU2(1,NP1,NP2)
      GO TO 24
C
C     NTYCAR=2  SUIVENT NOEUD1,NOEUD2,IPAS,IOPT1,IOPT2
C                       ( 5 ENTIERS )
C
    2 CALL LECTU5(1,NOEUD1,NOEUD2,IPAS,IOPT1,IOPT2)
      GO TO (90,100),IOPT1
   90 IF(IOPT2-1) 91,93,94
C
C     IOPT1=1  IOPT2=0  LA SEULE DIRECTION X1 EST DONNEE
C                       SUIVENT COSX1X,COSX1Y,COSX1Z (3 REELS )
C
   91 DO 92 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=-IM
   92 CONTINUE
      IM=IM+6
      CALL LECTUT(2,VET ,3)
      DO 81 K=1,3
      VAX(IA+K-1)=DBLE(VET(K))
   81 CONTINUE
      IA=IA+3
      GO TO 9
C
C     IOPT1=1  IOPT2=1  SUIVENT COSX1X,COSX1Y,COSX1Z
C                               COSX2X,COSX2Y,COSX2Z (6 REELS )
C
   93 DO 95 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=IM
   95 CONTINUE
      IM=IM+12
      CALL LECTUT(2,VET ,6)
      DO 82 K=1,6
      VAX(IA+K-1)=DBLE(VET(K))
   82 CONTINUE
      IA=IA+6
      GO TO 9
C
C     IOPT1=1  IOPT2=2  SUIVENT COSX1X,COSX1Y,COSX1Z (3 REELS)
C                          PUIS NP1,NP2              (2 ENTIERS)
C
   94 DO 96 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=IM
   96 CONTINUE
      IM=IM+12
      GO TO 25
C
  100 CALL LECTU2(1,NP1,NP2)
      IF(IOPT2-1) 101,102,103
C
C     IOPT1=2  IOPT2=0  LA SEULE DIRECTION X1 EST DONNEE
C                       SUIVENT  NP1,NP2 (2 ENTIERS)
C
  101 DO 104 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=-IM
  104 CONTINUE
      IM=IM+6
      IA=IA+3
      GO TO 24
C
C     IOPT1=2  IOPT2=1  SUIVENT NP1,NP2 (2 ENTIERS)
C                       PUIS    COSX2X,COSX2Y,COSX2Z (3 REELS)
C
  102 DO 105 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=IM
  105 CONTINUE
      IM=IM+12
      I1=II+3
      CALL LECTUT(2,VET ,3)
      DO 83 K=1,3
      VAX(I1+K-1)=DBLE(VET(K))
   83 CONTINUE
      IA=IA+6
      GO TO 24
C
C     IOPT1=2  IOPT2=2  SUIVENT NP1,NP2,NP3,NP4 (4 ENTIERS)
C
  103 DO 106 K=NOEUD1,NOEUD2,IPAS
      NOFR(K)=IM
  106 CONTINUE
      IM=IM+12
      IA=IA+6
      GO TO 34
C
    9 CONTINUE
C
      END
