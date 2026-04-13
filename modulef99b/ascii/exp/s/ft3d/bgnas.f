      SUBROUTINE BGNAS(I)
      INTEGER I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : ASSOCIE LE NOM I AUX COMPOSANTS ELEMENTAIRES SUIVANTS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      REAL BIDON(4)
      INTEGER IBID(1)
C
      IF(INDAS.GE.MAXAS)CALL BUG3D(14)
      INDAS=INDAS+1
      IF(INDAS.GT.1)CALL PERFGN(7,BIDON,BIDON,BIDON,0,0,0,IBID,' ')
      ASSTK(INDAS)=I
      CALL PERFGN(6,BIDON,BIDON,BIDON,I,0,0,IBID,' ')
      END
