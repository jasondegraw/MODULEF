      SUBROUTINE CLIP(FLAG)
      LOGICAL FLAG
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CLIPPING
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C     MATSCE :MATRICE TANSFORMATION COORD. UTILISATEUR COORD. ECRAN
      FCLIP=FLAG
      CALL CLIPHD(FLAG)
      END
