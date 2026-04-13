      SUBROUTINE INQMQT(MXQATX)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RENVOIE: MXQATX=0 SI LA QUALITEE MAXI DU TEXTE EST HARD_WARE
C  ---            MXQATX=1 SI LA QUALITEE MAXI DU TEXTE EST SOFT_WARE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER MXQATX
      REAL BIDON(3)
      INTEGER ICH(1),I
      CALL PERFGN(31,BIDON,BIDON,BIDON,MXQATX,I,I,ICH,' ')
      END
