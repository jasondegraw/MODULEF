      SUBROUTINE CURVE3(X,Y,Z,NB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE LA LIGNE DEFINIE PAR LES NB POINTS (X,Y,Z)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NB,I
      REAL X(NB),Y(NB),Z(NB)

      CALL MOV3TO(X(1),Y(1),Z(1))
      DO 1 I=2,NB
1     CALL LIN3TO(X(I),Y(I),Z(I))
      END
