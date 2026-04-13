      SUBROUTINE INQSGM(I)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RETOURNE I : LE NOMBRE DE SEGMENTS GERES SUR LE TERMINAL
C  ---   COURANT  ( SI I=0 PAS DE GESTION DES SEGMENTS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER I
      INTEGER IBID(2)
      REAL BIDON(2)
      CALL PERFGN(33,BIDON,BIDON,BIDON,I,0,0,IBID,' ')
      END
