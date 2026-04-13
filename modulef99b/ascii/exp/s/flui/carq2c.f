      SUBROUTINE CARQ2C (X,U,DT,XS,DTS,NA,ZZ,IERR)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION X(2),U(2),T(4),Y(4),XS(2)
      DATA ZERO,UN/-.00000000001,1.00000000001/
      IERR=0
      IF((ABS(U(1))+ABS(U(2)))*DT.LE.1.D-12) THEN
       DTS=DT
       XS(1)=X(1)+U(1)*DT
       XS(2)=X(2)+U(2)*DT
       NA=0
       RETURN
      END IF
       IF(ABS(U(1)).LT.1.D-30) THEN
C      U//OY
       T(1)=-X(2)/U(2)
       T(2)=-1.D+20
       T(3)=(1-X(2))/U(2)
       T(4)=-1.D+20
      ELSE IF(ABS(U(2)).LT.1.D-30) THEN
C     U//OX
       T(1)=-1.D+20
       T(2)=(1-X(1))/U(1)
       T(3)=-1.D+20
       T(4)=-X(1)/U(1)
      ELSE
       T(1)=-X(2)/U(2)
       T(2)=(1.-X(1))/U(1)
       T(3)=(1.-X(2))/U(2)
       T(4)=-X(1)/U(1)
      END IF
      I=1
      ZZP=ZZ
      IF(T(I).GT.ZERO.AND.NA.NE.I.AND.U(2).LE.0.D0) THEN
       XX=X(1)+U(1)*T(1)
       YY=0.
       ZZ=XX
       IF(XX.GT.ZERO.AND.XX.LT.UN) GOTO 100
      END IF
      I=2
      IF(T(I).GT.ZERO.AND.NA.NE.I.AND.U(1).GE.0.D0) THEN
       XX=1.
       YY=X(2)+U(2)*T(2)
       ZZ=YY
       IF(YY.GT.ZERO.AND.YY.LT.UN) GOTO 100
      END IF
      I=3
      IF(T(I).GT.ZERO.AND.NA.NE.I.AND.U(2).GE.0.D0) THEN
       XX=X(1)+U(1)*T(3)
       YY=1.
       ZZ=1.-XX
       IF(XX.GT.ZERO.AND.XX.LT.UN) GOTO 100
      END IF
       I=4
      IF(T(I).GT.ZERO.AND.NA.NE.I.AND.U(1).LE.0.D0) THEN
       XX=0.
       YY=X(2)+U(2)*T(4)
       ZZ=1.-YY
       IF(YY.GT.ZERO.AND.YY.LT.UN) GOTO 100
      END IF
      IF(NA.EQ.1.AND.U(2).LT.0.D0) GOTO 50
      IF(NA.EQ.2.AND.U(1).GT.0.D0) GOTO 50
      IF(NA.EQ.3.AND.U(2).GT.0.D0) GOTO 50
      IF(NA.EQ.4.AND.U(1).LT.0.D0) GOTO 50
       PRINT 1010,X,U,DT,NA
 1010  FORMAT(' CARQ2C: PROBLEME DE CALCUL POUR SORTIR DE L''ELEMENT '/
     +        ' REFERENCE ,'/' X(1) = ',F20.16,' X(2) = ',F20.16/
     +        ' U(1) = ',G22.16,' U(2) = ',G22.16/' DT = ',G22.16/
     +        ' ARETE D''ENTRE = ',I12)
       IERR=2
       DTS=0.
       CALL ARRET(85)
       RETURN
   50 CONTINUE
       ZZ=1.D0-ZZP
       IERR=1
       DTS=0.D0
       XS(1)=X(1)
       XS(2)=X(2)
       RETURN
  100 IF(T(I).LT.DT) THEN
       ZZ=MAX(1.D-10,MIN(ZZ,.999999999D0))
       NA=I
       DTS=T(I)
       XS(1)=XX
       XS(2)=YY
      ELSE
       NA=0
       DTS=DT
       XS(1)=X(1)+U(1)*DT
       XS(2)=X(2)+U(2)*DT
      END IF
      END
