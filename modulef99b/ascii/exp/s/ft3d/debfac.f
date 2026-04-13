      SUBROUTINE DEBFAC(I)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DESCRIPTION D'UNE FACETTE ( I = 0 CONTOUR EXTERIEUR
C  ---   DEBUT                      ( I = 1 TROU )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(4)
      INTEGER IBID(1),I
C
      CALL PERFGN(9,BIDON,BIDON,BIDON,I,0,0,IBID,' ')
      RETURN
      END
