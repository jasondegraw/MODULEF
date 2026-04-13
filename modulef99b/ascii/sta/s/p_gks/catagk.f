      SUBROUTINE CATAGK(ICHAR)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C DEFINITION DE LA TAILLE DES CARACTERES , SIMULANT LES CARACTERS
C HARD 4014   (PERIPHERIQUE GKS )
C**********************************************************************
C  G. LE MEUR ,LAL 1987
C**********************************************************************
      IF (ICHAR.EQ.1) H=0.48889
      IF (ICHAR.EQ.2) H=0.445238
      IF (ICHAR.EQ.3) H=0.296825
      IF (ICHAR.EQ.4) H=0.270635
      CALL GSCHH(H)
        CALL GSTXFP(1,0)
      RETURN
      END
