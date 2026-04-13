      SUBROUTINE KILLG(NAME)
      INTEGER NAME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DETRUIT LE DESSIN DE NOM NAME
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL BIDON(4)
C
      NOM6C(1)=NAME
      CALL PERFGN(15,BIDON,BIDON,BIDON,0,0,0,NOM6C,' ')
      END
