      SUBROUTINE RECT(X,Y,X2,Y2)
C     TRACE UN RECTANGLE
      REAL X,Y,X2,Y2
C============================================================
      CALL LINSRN(X,Y,X2,Y)
      CALL LINSRN(X2,Y,X2,Y2)
      CALL LINSRN(X2,Y2,X,Y2)
      CALL LINSRN(X,Y2,X,Y)
      END
