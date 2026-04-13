      SUBROUTINE INQCUR(OUINON)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RENVOIE : OUINON = .TRUE.  SI LE TERMINAL COURANT A UNE ENTREE
C  ---                      .FALSE. SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      LOGICAL OUINON
      REAL BIDON(3)
      INTEGER ICH(2),I,I1

      CALL PERFGN(30,BIDON,BIDON,BIDON,I1,I,I,ICH,' ')
      OUINON=I1.EQ.0
      END
