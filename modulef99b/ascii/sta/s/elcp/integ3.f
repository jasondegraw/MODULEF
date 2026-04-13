      SUBROUTINE INTEG3(COORBA,POIDS,I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. INTEG3 (ELEMENT DE COQUE 'TRIA DKTC')
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DE DEGRE 2
C ---
C
C PARAMETRES D'ENTREE :
C -------------------
C  I     : NUMERO DU NOEUD D'INTEGRATION
C
C PARAMETRES DE SORTIE : REMPLIR LE COMMON GEODIF
C --------------------
C COORBA : TABLEAU COORBA(3). COORDONNEES BARYCENTRIQUES DU I-EM POINT
C          D'INTEGRATION NUMERIQUE
C POIDS  : TABLEAU POIDS DU I-EME POINT D'INTEGRATION
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION COORBA(3),POIDS,ALA(3)
      DIMENSION IA(3,3)
      DATA IA/1,2,3,2,3,1,3,1,2/
      DATA ALA/.5D0,.5D0,.0D0/
C
      DO 1 J = 1, 3
        I1        = IA(I,J)
        COORBA(J) = ALA(I1)
    1 CONTINUE
      POIDS       = 0.333333333333333D0
      RETURN
      END
