      SUBROUTINE CLEAN
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : EFFACE L'ECRAN
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(4)
      INTEGER IBID(1)
C
      CALL PERFGN(11,BIDON,BIDON,BIDON,0,0,0,IBID,' ')
      RETURN
      END
