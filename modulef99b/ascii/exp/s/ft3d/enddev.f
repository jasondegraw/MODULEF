      SUBROUTINE ENDDEV(I)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :   TERMINE L'UTILISATION DU DEVICE DE SORTIE
C          SI I>= 0 FIN TOTALE
C          SINON    FIN TEMPORAIRE 
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(4)
      INTEGER IBID(1),I
C
      CALL PERFGN(21,BIDON,BIDON,BIDON,I,0,0,IBID,' ')
      END
