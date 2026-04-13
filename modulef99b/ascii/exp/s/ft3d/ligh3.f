      SUBROUTINE  LIGH3(ITEN,ICLI,ICOU)
      INTEGER ITEN,ICLI,ICOU
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINITION DE : BRILLANCE CLIGNOTEMENT COULEUR
C  ---   ICOU = NUMERO DE LA COULEUR DANS LA TABLE DES COULEURS
C        ICOU = 0 POUR COULEUR DU FOND
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(4)
      INTEGER IBID(2)
C
      CALL PERFGN(2,BIDON,BIDON,BIDON,ITEN,ICLI,ICOU,IBID,' ')
      END
