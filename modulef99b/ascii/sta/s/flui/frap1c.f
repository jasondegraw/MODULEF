      SUBROUTINE FRAP1C (R,Z,A1,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       FRAP1C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FRAP1C CALCULE LA CONTRIBUTION A LA MATRICE DE RIGIDITE
C     ELEMENTAIRE DES TERMES QUI DIFFERENT DU PROBLEME EN PSI ,
C     POUR LE PROBLEME II EN C.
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
      DIMENSION R(*),Z(*),A1(*),AE(3,*),AUX(3,3),
     +          T(3)
      COMMON /COEL00/ R21,Z21,R31,Z31,R32,Z32,S1M,S2M,S3M,
     +                DELTA,S1M3,S2M3,S3M3,SGN
C     CALCULS PRELIMINAIRES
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
C
C     PREMIER TERME DE LA MATRICE ELEMENTAIRE:
      T(1)=S1M*S1M+S3M*S3M
      T(2)=S1M*S1M+S2M*S2M
      T(3)=S2M*S2M+S3M*S3M
C
      SGN=DELTA/ABS(DELTA)
      SGN3=SGN/3.
C
      DO 1 I=1,3
      DO 1 J=1,3
    1 AUX(I,J)=T(I)*A1(J)*SGN3
C
      AE(1,1)=-AUX(1,2)+AUX(1,3)
      AE(1,2)= AUX(1,1)-AUX(1,3)
      AE(1,3)=-AUX(1,1)+AUX(1,2)
      AE(2,1)=-AUX(2,2)+AUX(2,3)
      AE(2,2)= AUX(2,1)-AUX(2,3)
      AE(2,3)=-AUX(2,1)+AUX(2,2)
      AE(3,1)=-AUX(3,2)+AUX(3,3)
      AE(3,2)= AUX(3,1)-AUX(3,3)
      AE(3,3)=-AUX(3,1)+AUX(3,2)
C
C     FIN DE FRAP1C
      END
