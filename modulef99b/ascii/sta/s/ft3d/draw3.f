      SUBROUTINE DRAW3(ITYP)
      INTEGER ITYP
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINITION DU GRAPHISME DES TRAITS : ITYP
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     DEFINI TYPE TRACE  DE LIGNE
      include 'data_f3d.ins'
      INTEGER IBID(2)
      REAL BIDON(3)
C
      IDRAW=ITYP
      CALL PERFGN(3,EPAIS,EPAIS,BIDON,IDRAW,0,0,IBID,' ')
      END
