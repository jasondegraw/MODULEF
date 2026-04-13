      SUBROUTINE INQNCO(COUL)
C     RENVOIE LE NUMERO COURANT DE COULEUR
      INTEGER COUL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER IBID(2)
      REAL BIDON(2)
      CALL PERFGN(34,BIDON,BIDON,BIDON,COUL,0,0,IBID,' ')
      END
