      SUBROUTINE HIGHLT(NOM,I)
      INTEGER NOM,I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : MISE EN EVIDENCE ( CLIGNOTEMENT OU ...) DU DESSIN NOM SI I = 1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C      MET EN VALEUR LE SEGMENT NOM
C     I=0 NORMAL
C     I=1 MISE EN VALEUR
      include 'data_f3d.ins'
      REAL BIDON(4)
C
      NOM6C(1)=NOM
      CALL PERFGN(12,BIDON,BIDON,BIDON,I,0,0,NOM6C,' ')
      END
