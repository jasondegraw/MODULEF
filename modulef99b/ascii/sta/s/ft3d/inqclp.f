      SUBROUTINE INQCLP(FCLP2,FCLP3,FCLPZ)
      LOGICAL FCLP2,FCLP3,FCLPZ
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : INTERROGATION DES FLAGS DE CLIPPPING, ELLE RENVOIE:
C  ---   FCLP2 CLIPPING 2D
C     FCLP3 CLIPPING 3D SUR LES 4 PLANS
C     FCLPZ CLIPPING 3D EN PROFONDEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      FCLP2=FCLIP
      FCLP3=FCLIP3
      FCLPZ=FCLIPZ
      END
