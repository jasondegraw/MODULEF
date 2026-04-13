      SUBROUTINE PUSH
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : INDIQUE LE DEBUT D'UNE OCCURENCE D'OBJET
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C     RECOPIE LA MATRICE DU NIVEAU INFERIEUR AU NIVEAU COURANT

      INDSTK=INDSTK+1
      IF(INDSTK.GT.8)CALL BUG3D(1)
      CALL MATUNI(MATSTK(1,1,INDSTK))
      END
