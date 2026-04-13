      SUBROUTINE PREPG1(NOE,NCODSA,NTDL,NBREMO,MUNE,NVOIS,N2,N3,N4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :    CALCUL DU POINTEUR AMAT4
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   --------------------
C   MUNE     : CF TAVOIS
C   NVOIS    : CF TAVOIS
C   N2         N2(1)=NBRE TOTAL DE COEF NON NULS DE LA MATRICE
C              N2(2)=TAILLE DE LA MATRICE ET DE SON POINTEUR NO DES COLO
C   N3       : N3(1)=0     N3(2)=NTDL
C   N4       : N4=AMAT4 (VOIR PLUS HAUT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : X.DESROCHES  P.JOLY LAN PARIS 15/10/79
C  ...................................................................
      DIMENSION N2(*),N3(*),N4(*),MUNE(*),NVOIS(*)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC
     +,INILEC,IFILL
C
      IF(NCODSA) 20,21,22
C     ------   MATRICE SYMETRIQUE   ------
   22 N4(1)=0
      I1=1
      DO 1 I=1,NOE
         NDLNV=0
C
C   CALCUL DU NOMBRE DE D.L. DE NOEUDS VOISINS ASSOCIES A CHAQUE
C   D.L. DU NOEUD I (NDLNV)
C
         IGHJKL=MUNE(I)
         IGHJK1=MUNE(I+1)-1
         DO 2 II=IGHJKL,IGHJK1
            J=NVOIS(II)
            IF(J-I) 23,2,2
   23       NBDLJ=NDL(J+1)-NDL(J)
            NDLNV=NDLNV+NBDLJ
    2    CONTINUE
C
C   BOUCLE SUR LES D.L. DU NOEUD I
C
         I2=I1+NDL(I+1)-NDL(I)-1
         III=1
         DO 3 K=I1,I2
            N4(K+1)=N4(K)+NDLNV+III
            III=III+1
    3    CONTINUE
         I1=I2+1
    1 CONTINUE
      GO TO 25
C     ------   MATRICE DIAGONALE   ------
   21 N4(1)=0
      N4(2)=NTDL
C
C     MISE A JOUR DES TABLEAUX N2 ET N3 (ALIAS AMAT2 AMAT3)
C
      N2(1)=NTDL
      GO TO 26
   25 N2(1)=N4(NTDL+1)
   26 N2(2) = N2(1) * ( 1 + NBREMO)
      N3(1)=0
      N3(2)=NTDL
      RETURN
C     ------   MATRICE NON SYMETRIQUE   ------
   20 N4(1)=0
      I1=1
      DO 10 I=1,NOE
         NDLNV=0
C
C   CALCUL DU NOMBRE DE D.L. DE NOEUDS VOISINS ASSOCIES A CHAQUE
C   D.L. DU NOEUD I (NDLNV)
C
         IGHJKL=MUNE(I)
         IGHJK1=MUNE(I+1)-1
         DO 12 II=IGHJKL,IGHJK1
            J=NVOIS(II)
            NDLNV=NDLNV+NDL(J+1)-NDL(J)
   12    CONTINUE
C
C   BOUCLE SUR LES D.L. DU NOEUD I
C
         I2=I1+NDL(I+1)-NDL(I)-1
         DO 13 K=I1,I2
            N4(K+1)=N4(K)+NDLNV
   13    CONTINUE
         I1=I2+1
   10 CONTINUE
      GO TO 25
      END
