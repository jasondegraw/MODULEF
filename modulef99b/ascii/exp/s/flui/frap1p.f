      SUBROUTINE FRAP1P (R,Z,AE,ISAUT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   FRAP1P
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FRAP1P CALCULE LES MATRICES DE RIGIDITE ELEMENTAIRES DU
C     PROBLEME I EN PSI.
C
C     PARAMETRES:
C     -----------
C         R,Z:  TABLEAUX UNIDIMENSIONNELS DE TAILLE 3 MOTS CONTENANT
C               LES COORDONNEES DES NOEUDS DE L'ELEMENT CONSIDERE.
C         AE:   TABLEAU UNIDIMENSIONNEL DE TAILLE 6 MOTS CONTENANT
C               A LA SORTIE LA MATRICE ELEMENTAIRE CALCULEE
C               (SYMETRIQUE). ORDRE DE RANGEMENT DE LA MATRICE
C               ELEMENTAIRE DANS AE:
C                                     1 2 4
C                                     - 3 5
C                                     - - 6
C         ISAUT: =0: IPROBL=1
C                =1: IPROBL=4
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION R(*),Z(*),AE(*)
      COMMON /COEL00/ R21,Z21,R31,Z31,R32,Z32,S1M,S2M,S3M,
     +                DELTA,S1M3,S2M3,S3M3,SGN
C
C     REMPLISSONS LE COMMON /COEL00/:
      R21=R(2)-R(1)
      Z21=Z(2)-Z(1)
      R31=R(3)-R(1)
      Z31=Z(3)-Z(1)
      R32=R(3)-R(2)
      Z32=Z(3)-Z(2)
      S1M=1./(R(1)+R(2))
      S2M=1./(R(2)+R(3))
      S3M=1./(R(3)+R(1))
      DELTA=Z21*R31-Z31*R21
C
      IF (ISAUT.EQ.1)     RETURN
C     CALCULONS LA MATRICE ELEMENTAIRE:
      A=(S1M+S2M+S3M)/(3.*ABS(DELTA))
      AE(1)=A*(R32*R32+Z32*Z32)
      AE(2)=-A*(R31*R32+Z31*Z32)
      AE(3)=A*(R31*R31+Z31*Z31)
      AE(4)=A*(R21*R32+Z21*Z32)
      AE(5)=-A*(R21*R31+Z21*Z31)
      AE(6)=A*(R21*R21+Z21*Z21)
C
C     FIN DU SP FRAP1P.
      END
