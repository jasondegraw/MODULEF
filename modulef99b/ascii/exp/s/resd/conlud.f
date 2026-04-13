      SUBROUTINE CONLUD(NTDL,MAT4,MAT5,A,CA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CONLUD
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LA  MATRICE DE CONDITIONNEMENT
C ----  ASSOCIEE A LA FACTORISATION DE GAUSS INCOMPLETE
C       A = L.U  OU L+U A LA MEME STRUCTURE QUE A
C       VERSION REELLE DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   NTDL    : ORDRE DU SYSTEME
C   MAT4    : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C   MAT5    : POINTEUR AMAT5 SUR LES COLONNES
C   A       : MATRICE STOCKEE SUIVANT LA SD AMAT
C
C    PARAMETRE DE SORTIE:
C    -------------------
C   CA      : MATRICE   DE CONDITIONNEMENT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY       LABO ANALYSE NUMERIQUE PARIS MARS 1982
C ......................................................................
      DOUBLE PRECISION A(*),CA(*),S,CAK
      DIMENSION MAT4(*),MAT5(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
 1000 FORMAT(' SP CONLUD :',I6,'EME COEFFICIENT DIAGONAL NUL',G15.6)
 1001 FORMAT(' SP CONLUD :',I6,' COEFFICIENTS DIAGONAUX SUR',I6,
     +' SONT NULS')
C
      CAK = 1.D0
      NCAK = 0
      N=MAT5(NTDL+1)
      DO 10 I=1,N
   10 CA(I)=0.D0
      DO 1 I=1,NTDL
      K1=MAT4(I)+1
      K2=MAT4(I+1)
      DO 2 K=K1,K2
      S=0.D0
      J=MAT5(K)
      MIJ=MIN(I,J)
      KJ=MAT4(J+1)
      DO 3 K3=K1,K2
      J3=MAT5(K3)
      IF(J3-MIJ) 9,11,11
    9 IF(ABS(CA(K3)).LT.1.D-08) GO TO 3
      L1=MAT4(J3)+1
      L2=MAT4(J3+1)
      DO 4 L3=L1,L2
      IF(MAT5(L3)-J) 4,5,4
    5 S=S+CA(K3)*CA(L3)
      GO TO 3
    4 CONTINUE
    3 CONTINUE
   11 IF(I-J) 8,7,6
C                        CALCUL DE L(I,J)
    6 CA(K)=(A(K)-S)/CA(KJ)
      GO TO 2
C                        CALCUL DE U(I,I)
    7 CA(K)=A(K)-S
      IF(ABS(CA(K)).LT.1.D-08) GO TO 12
      CAK=CA(K)
      GO TO 1
   12 IF(IMPRE.GE.7) WRITE (IMPRIM,1000) I,CA(K)
      NCAK=NCAK+1
      CA(K)=CAK
      GO TO 1
C                        CALCUL DE U(I,J)
    8 CA(K)=A(K)-S
    2 CONTINUE
    1 CONTINUE
      IF(NCAK.GT.0.AND.IMPRE.GE.5) WRITE (IMPRIM,1001) NCAK,NTDL
      END
