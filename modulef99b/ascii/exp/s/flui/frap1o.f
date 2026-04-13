      SUBROUTINE FRAP1O (R,Z,A1,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       FRAP1O
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FRAP1O CALCULE LA CONTRIBUTION A LA MATRICE DE RIGIDITE
C     ELEMENTAIRE DES TERMES QUI DIFFERENT DE CEUX DU PROBLEME EN C
C     POUR LE PROBLEME III EN OMEGA.
C
C     PARAMETRES:
C     -----------
C        R,Z:        TABLEAUX UNIDIMENSIONNELS DE TAILLE 3 MOTS
C                    CONTENANT LES COORDONNEES DES NOEUDS DE
C                    L'ELEMENT CONSIDERE.
C        A1 :        TABLEAU UNIDIMENSIONNEL DE TAILLE 3 MOTS
C                    CONTENANT A L'ENTREE LES VALEURS DE A1
C                    EN CHACUN DES NOEUDS DE L'ELEMENT
C                    CONSIDERE.
C        AE:         TABLEAU BIDIMENSIONNEL DE 3 LIGNES ET 3 COLONNES
C                    CONTENANT A LA SORTIE LA MATRICE DE RIGIDITE
C                    ELEMENTAIRE NON SYMETRIQUE.
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION R(*),Z(*),A1(*),AE(3,*)
      COMMON /COEL00/ R21,Z21,R31,Z31,R32,Z32,S1M,S2M,S3M,
     +                DELTA,S1M3,S2M3,S3M3,SGN
C     REMPLISSONS LE COMMON /COEL00/:
      R21=R(2)-R(1)
      Z21=Z(2)-Z(1)
      R31=R(3)-R(1)
      Z31=Z(3)-Z(1)
      R32=R(3)-R(2)
      Z32=Z(3)-Z(2)
      S1M=1./(R(1)+R(2))
      S2M=1./(R(2)+R(3))
      S3M=1./(R(1)+R(3))
      DELTA=Z21*R31-Z31*R21
      SGN=DELTA/ABS(DELTA)
C
C     PREMIER TERME DE LA MATRICE ELEMENTAIRE:
      SGN23=(SGN*2.)/3.
      A=(-R32*A1(1)+R31*A1(2)-R21*A1(3))*SGN23
C
      S1M3=S1M*S1M*S1M
      S2M3=S2M*S2M*S2M
      S3M3=S3M*S3M*S3M
C
      AE(1,2)=-S1M3*A
      AE(2,1)=AE(1,2)
      AE(1,3)=-S3M3*A
      AE(3,1)=AE(1,3)
      AE(1,1)=AE(1,2)+AE(1,3)
      AE(2,3)=-S2M3*A
      AE(3,2)=AE(2,3)
      AE(2,2)=AE(1,2)+AE(2,3)
      AE(3,3)=AE(1,3)+AE(2,3)
C
C     FIN DU SP FRAP1O
      END
