      SUBROUTINE INTEG7(ALAMB,POIDS,I)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.  INTEG7
C                      ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : DONNE UN SCHEMA D INTEGRATION EXACT POUR LES POLYNOMES
C ---   : DE DEGRE 5 (SCHEMA A 7 POINTS).
C
C PARAMETRES D ENTREE  :
C -------------------
C  I       : NUMERO DU NOEUD D INTEGRATION
C
C PARAMETRES DE SORTIE  :
C --------------------
C ALAMB    : TABLEAU ALAMB(3). AVEC ALAMB(J) = J-EME COORDONNEE
C            BARYCENTRIQUE  DU NOEUD I.
C POIDS    : POIDS DU I-EME POINT D INTEGRATION
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR  : A. HASSIM INRIA NOVEMBRE 1981
C .....................................................................
C
      DOUBLE PRECISION ALAMB(3),POIDS
      DIMENSION AM(3),IA(3,3),AL1(2),AL2(2),AMAS(2)
C  2 PREMIERES COORDONNEES BARYCEN. A UNE PERMUTATION CIRCULAIRE PRES
      DATA AL1/   0.797426985353087 ,
     +            0.470142064105115 /
      DATA AL2/   0.101286507323456 ,
     +            0.470142064105115 /
C  POIDS
      DATA AMAS/  0.125939180544827 ,
     +            0.132394152788506  /
C
      DATA IA/ 1,2,3,2,3,1,3,1,2 /
      IF(I .NE. 7) GO TO 2
      DO 1 J   = 1 , 3
      ALAMB(J) = 1.D0 / 3.D0
    1 CONTINUE
      POIDS    = .225D0
      RETURN
    2 CONTINUE
C  ALGORITHME DE NUMEROTATION DES NOEUDS D INTEGRATION
C  APRES PRISE EN COMPTE DES SYMETRIES.
      I2       = MOD(I-1,3) + 1
      I3       = (I-1) / 3 + 1
      AM(1)    = AL1(I3)
      AM(2)    = AL2(I3)
      AM(3)    = 1.D0 - AM(1) - AM(2)
      DO 3 J   = 1 , 3
      I1       = IA(I2,J)
      ALAMB(J) = AM(I1)
    3 CONTINUE
      POIDS    = AMAS(I3)
      END
