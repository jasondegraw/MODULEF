      INTEGER FUNCTION MAXDIF(N1,N2,N3,N4)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FONCTION RETOURNANT LE MAXIMUM PLUS UN DES VALEURS ABSOLUES DES
C ---   DIFFERENCES ENTRE LES VALEURS ENTIERES D'ENTREE.
C       MAXDIF = 1 + MAX (|N1-N2|,|N1-N3|,|N1-N4|,|N2-N3|,|N2-N4|,|N3-N4
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C   N1,N2,N3,N4 : 4 ENTIERS CONSIDERES POUR LE CALCUL DE MAXDIF.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
      INTEGER N1,N2,N3,N4
C
      MAXDIF=MAX(ABS(N1-N2),ABS(N1-N3),ABS(N1-N4),ABS(N2-N3),
     +            ABS(N2-N4),ABS(N3-N4))
C
      END
