      SUBROUTINE CLOSEG
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : FERMETURE DU DESSIN
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL BIDON(4)
      INTEGER IZERO(2)
C
C     INDNAM=INDEX DE LA PILE DES NOMS DE SEGMENTS
C     NAMSTK=PILE DES NOMS DE SEGMENTS
C     MAXSTK=HAUTEURE MAXI DE LA PILE DES NOMS DE SEGMENTS
      INDNAM=INDNAM-1
      IF(INDNAM.LT.0)CALL BUG3D(4)
      IZERO(1) = 0
      CALL PERFGN(14,BIDON,BIDON,BIDON,IZERO,IZERO,NOM6C,NOM6C,' ')
      IF(INDNAM.GT.0)NOM6C(1)=NAMSTK(INDNAM)
      IF(INDNAM.GT.0)CALL PERFGN(13,BIDON,BIDON,BIDON,IZERO,IZERO,IZERO,
     &  NOM6C,' ')
      END
