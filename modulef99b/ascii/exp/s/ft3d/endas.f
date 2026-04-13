      SUBROUTINE ENDAS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : FINI L'ASSOCIATION FAITE PAR BGNAS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL BIDON(4)
      INTEGER IBID(1)
C
      INDAS=INDAS-1
      IF(INDAS.LT.0)CALL BUG3D(15)
      CALL PERFGN(7,BIDON,BIDON,BIDON,0,0,0,IBID,' ')
      IF(INDAS.GT.0)CALL PERFGN(6,BIDON,BIDON,BIDON,
     +     ASSTK(INDAS),0,0,IBID,' ')
      END
