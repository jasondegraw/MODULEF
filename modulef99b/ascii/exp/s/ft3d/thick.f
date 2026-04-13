      SUBROUTINE THICK(EPAISS)
      REAL EPAISS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINITION DE L'EPAISSEUR DES TRAITS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER IBID(2)
      REAL BIDON(3)
C
      EPAIS=ABS(EPAISS)
      CALL PERFGN(3,EPAIS,EPAIS,BIDON,IDRAW,0,0,IBID,' ')
      END
