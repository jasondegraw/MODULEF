      SUBROUTINE DRECT(X,Y,DX,DY)
C     TRACE UN RECTANGLE
      REAL X,Y,DX,DY
C===============================================================
      CALL LINSRN(X,Y,X+DX,Y)
      CALL LINSRN(X+DX,Y,X+DX,Y+DY)
      CALL LINSRN(X+DX,Y+DY,X,Y+DY)
      CALL LINSRN(X,Y+DY,X,Y)
      END 

