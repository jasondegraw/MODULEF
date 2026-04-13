      SUBROUTINE GETHIT(HITSEG,HITNAM)
      INTEGER HITSEG,HITNAM
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT : RETOURNE LE NOM D'UN DESSIN DESIGNE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER DESIGN(2),LEVEL(1)
      REAL BIDON(1)
C
      CALL ITRCTG(7,BIDON,BIDON,BIDON,DESIGN,LEVEL,LEVEL,' ')
      HITSEG=DESIGN(1)
      HITNAM=DESIGN(2)
      RETURN
      END
