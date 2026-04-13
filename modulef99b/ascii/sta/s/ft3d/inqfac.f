      SUBROUTINE INQFAC(OUINON)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RENVOIE: OUINON=.TRUE.  SI       EFFACEMENT SELECTIF
C  ---            OUINON=.FALSE. SI PAS D'EFFACEMENT SELECTIF
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      LOGICAL OUINON
      REAL BIDON(3)
      INTEGER ICH(1),I,I1

      CALL PERFGN(29,BIDON,BIDON,BIDON,I1,I,I,ICH,' ')
      OUINON=I1.EQ.0
      END
