      REAL FUNCTION ATANG(Y,X)
      REAL X,Y

      REAL PI,A,EPS
      DOUBLE PRECISION DY,DX
      DATA EPS/1.E-20/
      DATA PI/3.141592653/

      IF(ABS(X).GE.EPS.OR.ABS(Y).GE.EPS)GOTO 1
C     X=Y=0.
      ATANG=0.
      RETURN
1     CONTINUE
      IF(ABS(X).GE.EPS)GOTO 2
C     X=0.
      IF(Y.LT.0.)GOTO 3
C     Y>0.
      ATANG=PI/2.
      RETURN
3     CONTINUE
C     Y<0.
      ATANG=3.*PI/2.
      RETURN
2     CONTINUE
      IF(ABS(Y).GE.EPS)GOTO 4
C     Y=0.
      IF(X.LT.0.)GOTO 5
C     X>0.
      ATANG=0.
      RETURN
5     CONTINUE
C     X<0.
      ATANG=PI
      RETURN
4     CONTINUE
      IF(X.LT.0.)GOTO 6
C     X>0.
      DX=x
      dy=y
      A=ATAN(Dy/Dx)
      GOTO 100
6     CONTINUE
C     X<0.
      dy=y
      dx=x
      dx=abs(dx)
      A=PI-ATAN(Dy/dx)
100   CONTINUE
      IF(A.LT.0.)A=A+2.*PI
      IF(A.GT.(2.*PI))A=A-2.*PI
      ATANG=A
      END
