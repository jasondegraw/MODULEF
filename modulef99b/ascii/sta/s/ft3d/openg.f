      SUBROUTINE OPENG(NAME)
      INTEGER NAME
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : OUVERTURE D'UN DESSIN
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     INDNAM=INDEX DE LA PILE DES NOMS DE SEGMENTS
C     NAMSTK=PILE DES NOMS DE SEGMENTS
C     MAXSTK=HAUTEURE MAXI DE LA PILE DES NOMS DE SEGMENTS
      include 'data_f3d.ins'
      REAL BIDON(4)
 
      IF(INDNAM.GE.MAXSTK)CALL BUG3D(3)
      INDNAM=INDNAM+1
      IF(INDNAM.GT.1)CALL PERFGN(14,BIDON,BIDON,BIDON,0,0,0,NOM6C,' ')
      NAMSTK(INDNAM)=NAME
      NOM6C(1)=NAME
      CALL PERFGN(13,BIDON,BIDON,BIDON,0,0,0,NOM6C,' ')
      END
