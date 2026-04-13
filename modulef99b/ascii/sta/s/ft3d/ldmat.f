      SUBROUTINE LDMAT(DUMMAT)
      REAL DUMMAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : MATRICE DU NIVEAU DE PILE COURANT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER I,J
C
      DO 1 I=1,4
      DO 1 J=1,4
1      DUMMAT(I,J)=MATSTK(I,J,INDSTK)
      END
