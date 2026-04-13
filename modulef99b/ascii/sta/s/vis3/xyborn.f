      SUBROUTINE XYBORN(C,N,EX,EY)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION C(2,*),EX(*),EY(*)
      C1=1.E-6
      XMIN=1.E+30
      YMIN=XMIN
      XMAX=-XMIN
      YMAX=XMAX
      DO 1 I=1,N
      X=C(1,I)
      Y=C(2,I)
      XMIN=MIN(X,XMIN)
      XMAX=MAX(X,XMAX)
      YMIN=MIN(Y,YMIN)
      YMAX=MAX(Y,YMAX)
    1 CONTINUE
      A=(XMAX-XMIN)*C1
      B=(YMAX-YMIN)*C1
      EX(1)=XMIN+A
      EX(2)=XMAX-A
      EY(1)=YMIN+B
      EY(2)=YMAX-B
      END
