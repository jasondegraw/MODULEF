      SUBROUTINE INQCRC(NB,TAB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NB,TAB(5)
C     RENVOIE    NB=LE NOMBRE DE TOUCHES DE LA SOURIS 
C           TAB(NB)= LES CARACTERS RENDUS PAR CES TOUCHES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(2)
      INTEGER IBID(2)
 

      CALL ITRCTG(9,BIDON,BIDON,BIDON,NB,TAB,IBID,' ')
      END
