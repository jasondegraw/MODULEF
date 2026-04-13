      SUBROUTINE IDNOTA (NOMCAR,NOMINT)
C
C***********************************************************************
C     BUT : REMPLIR UNE COLONNE D'UN TABLEAU NOMINT(18,*) DE TYPE 4
C           DE 18 LIGNES AVEC UN NOM NOMCAR DE 72 CARACTERES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*72 NOMCAR,CARCAR
      INTEGER      NOMINT(18),NOMNOM(18)
      EQUIVALENCE  (CARCAR,NOMNOM(1))
C
      CARCAR(:72) = NOMCAR(:72)
      DO 1 I=1,18
      NOMINT(I) = NOMNOM(I)
    1 CONTINUE
C
      END
