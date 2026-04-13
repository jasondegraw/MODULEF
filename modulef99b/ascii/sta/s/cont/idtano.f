      SUBROUTINE IDTANO (NOMINT,NOMCAR)
C
C***********************************************************************
C     BUT : REMPLIR UN NOM NOMCAR DE 72 CARACTERES AVEC UNE COLONNE
C           D'UN TABLEAU NOMINT(18,*) DE TYPE 4 DE 18 LIGNES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*72 NOMCAR,CARCAR
      INTEGER      NOMINT(18),NOMNOM(18)
      EQUIVALENCE  (CARCAR,NOMNOM(1))
C
      DO 1 I=1,18
      NOMNOM(I) = NOMINT(I)
    1 CONTINUE
      NOMCAR(:72) = CARCAR(:72)
C
      END
