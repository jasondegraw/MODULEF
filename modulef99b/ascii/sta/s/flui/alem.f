      SUBROUTINE ALEM(X,Y,AA3,AE,DY,COEF)
C  *********************************************************
C              SUBROUTINE ALEM
C
C  BUT: CONSTRUCTION DES MATRICES ELEMENTAIRES
C  ---  POUR LE MODULE DAMIAN
C  *********************************************************
C  PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                IAN-CNR, PAVIA  DECEMBRE 1983
C  *********************************************************
      DOUBLE PRECISION X12,Y12,X23,Y23,X31,Y31,DL11,DL12,DL13,
     +                 DL22,DL23,DL33,DET,AA4,AE,AA3,DY,X,Y
      DIMENSION X(*),Y(*),AE(3,*),DY(*)
      X12= X(2)- X(1)
      Y12= Y(2)- Y(1)
      X23= X(3)- X(2)
      Y23= Y(3)- Y(2)
      X31= X(1)- X(3)
      Y31= Y(1)- Y(3)
      DL11=X23*X23+Y23*Y23
      DL12=X23*X31+Y23*Y31
      DL13=X12*X23+Y12*Y23
      DL22=X31*X31+Y31*Y31
      DL23=X31*X12+Y31*Y12
      DL33=X12*X12+Y12*Y12
      DET=X31*Y12-X12*Y31
      AA4=2.*DET
      AE(1,1)=DL11/AA4
      AE(1,2)=DL12/AA4
      AE(1,3)=DL13/AA4
      AE(2,2)=DL22/AA4
      AE(2,3)=DL23/AA4
      AE(3,3)=DL33/AA4
      AE(2,1)=AE(1,2)
      AE(3,1)=AE(1,3)
      AE(3,2)=AE(2,3)
      AA3=DET/6.
      DY(1)=X23/DET
      DY(2)=X31/DET
      DY(3)=X12/DET
      DO 2 I=1,3
      DO 1 J=1,3
      DL11=AE(I,J)
      AA4=DABS(DL11)
      IF(AA4.GT.1.D-6) GO TO 1
      AE(I,J)=0.D0
      AE(I,I)=AE(I,I)+DL11
    1 CONTINUE
      DL22=DY(I)
      DL33=DABS(DL22)
      IF(DL33.GT.1.D-6) GO TO 2
      DY(I)=0.D0
    2 CONTINUE
      DO 4 J=1,3
      DY(J)=DY(J)*COEF
      DO 3 I=1,3
    3 AE(I,J)=AE(I,J)*COEF
    4 CONTINUE
      END
