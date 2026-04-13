      SUBROUTINE CURVE2(X,Y,NB)
      INTEGER NB
      REAL X(NB),Y(NB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE LA LIGNE DEFINIE PAR LES NB POINTS (X Y)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER I

      CALL MOV2TO(X(1),Y(1))
      DO 1 I=2,NB
1     CALL LIN2TO(X(I),Y(I))
      END
