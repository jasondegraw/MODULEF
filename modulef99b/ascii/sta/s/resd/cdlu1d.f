      SUBROUTINE CDLU1D(NTDL,SIGMA,MAT4,MAT5,A,
     S                             MAC4,MAC5,CA,MAC7,CX,IND)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CDLU1D
C                    -----------
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LA  MATRICE DE CONDITIONNEMENT
C ----  ASSOCIEE A LA FACTORISATION DE GAUSS INCOMPLETE
C       DE A SUIVANT LA NOTION DE NIVEAU
C
C       VERSION DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   NTDL      : LE RANG DU SYSTEME
C   SIGMA     : PARAMETRE DE FACTORISATION
C   MAT4,MAT5 : LES POINTEURS ASSOCIES
C   A          : LA MATRICE DU SYSTEME
C   CX,IND    : TABLEAUX DE TRAVAIL
C
C   PARAMETRE DE SORTIE:
C   -------------------
C   MAC4,MAC5,MAC7 : LES POINTEURS ASSOCIES
C   CA             : LA MATRICE DE CONDITIONNEMENT
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A(*),CA(*),CX(NTDL)
      DIMENSION MAT4(*),MAT5(*),MAC4(*),MAC5(*)
      DIMENSION IND(NTDL),MAC7(NTDL)
      DOUBLE PRECISION SEUIL,CXI,CXJ
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
C
C     VALEURS SEUIL
C     -------------
C
      IMPR1=IABS(IMPRE)
      SEUIL=1.D-06
      IPIV=0
      CXI=DABS(A(MAT4(2)))
C
C     CALCUL DE LA MATRICE DE CONDITIONNEMENT
C     ---------------------------------------
C
      KC1=1
      K1=1
      DO 1 I=1,NTDL
      KC2=MAC4(I+1)
C     INITIALISATION DE IND ET CX
      DO 2 K=KC1,KC2
      J=MAC5(K)
      IND(J)=I
      CX(J)=0.D0
2     CONTINUE
C     INITIALISATION DE CX PAR A
      K2=MAT4(I+1)
      DO 3 K=K1,K2
      J=MAT5(K)
      CX(J)=A(K)
3     CONTINUE
      CX(I)=CX(I)*SIGMA
C     BOUCLE D'ELIMINATION DE LA PARTIE GAUCHE DE LA DIAGONALE
      DO 4 K=KC1,MAC7(I)
      J=MAC5(K)
      CXJ=CX(J)*CA(MAC4(J+1))
      DO 5 L=MAC7(J)+1,MAC4(J+1)-1
      JJ=MAC5(L)
      IF(IND(JJ).EQ.I) CX(JJ)=CX(JJ)-CXJ*CA(L)
5     CONTINUE
      CX(J)=CXJ
4     CONTINUE
C     STOCKAGE DE CX DANS CA
      DO 6 K=KC1,KC2-1
      J=MAC5(K)
      CA(K)=CX(J)
6     CONTINUE
      IF(DABS(CX(I)/CXI).LT.SEUIL) THEN
                    IPIV=IPIV+1
                    CX(I)=CXI
                                   ELSE
          IF(DABS(CX(I)).LT.SEUIL) THEN
                    CXI=CX(I)
          END IF
      END IF
      CA(KC2)=1.D0/CX(I)
      KC1=KC2+1
      K1=K2+1
1     CONTINUE
C
C     IMPRESSIONS
C     -----------
C
      IF(IMPR1.GE.2) THEN
      IF(IPIV.GT.0) WRITE(IMPRIM,1000) IPIV,NTDL
      END IF
C
      RETURN
1000  FORMAT(I5,' COEFFICIENTS DIAGONAUX SUR',I5,' SONT NULS')
      END
