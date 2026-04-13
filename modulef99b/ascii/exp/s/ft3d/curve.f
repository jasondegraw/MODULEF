      SUBROUTINE CURVE(X,Y,NB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE LA LIGNE DEFINIE PAR LES NB POINTS (X,Y)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NB,I
      REAL X(NB),Y(NB)

      CALL MOV3TO(X(1),Y(1),0.)
      DO 1 I=2,NB
1     CALL LIN3TO(X(I),Y(I),0.)
      END
