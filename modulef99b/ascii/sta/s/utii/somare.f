      INTEGER FUNCTION SOMARE ( NUME,ARET, NCGE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NUMERO LOCAL DU SOMMET DE L'ARETE ARET SUIVANT NCGE
C ---
C
C ENTREE :
C --------
C NUME : NUMERO DE L'EXTREMITES DE L'ARETE
C ARET : NUMERO DE L'ARETE LOCALE
C NCGE : TYPE DE L'ELEMENT
C
C SORTIE :
C --------
C SOMARE : NUMERO LOCAL DU SOMMET CORRESPONDANT A L'EXTREMITE NUME
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : L. FRANCEZ              SIMULOG                MARS 1995
C ...................................................................... 
C
      IMPLICIT NONE
C
      INTEGER NCGE, ARET, NUME
C
      INTEGER IFARET(2,12,6)
      DATA IFARET/ 1, 2,  22*0,
     &             1, 2,  2, 3,  3, 1, 18*0,
     &             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     &             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     &             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     &             5, 6,  6, 4, 6*0,
     &             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     &             4, 8,  5, 6,  6, 7,  7, 8,  8, 5/
C
C
      SOMARE = IFARET(NUME,ARET,NCGE-1)
C
      END
