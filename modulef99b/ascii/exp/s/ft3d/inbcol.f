      SUBROUTINE INBCOL(I)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RETOURNE I : LE NOMBRE DE COULEURS POSSIBLE SUR LE TERMINAL
C  ---   COURANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER I
      INTEGER IBID(2)
      REAL BIDON(2)
      CALL PERFGN(25,BIDON,BIDON,BIDON,I,0,0,IBID,' ')
      RETURN
      END
