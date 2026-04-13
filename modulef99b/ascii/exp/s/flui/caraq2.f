      SUBROUTINE CARAQ2 (C,X,ZZ,U,T,NA,IERR)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      COMMON /IMPRES/ NFIMP,IMPRE
      DIMENSION C(2,4),X(2),U(2,9),U1(2),U2(2),U3(2),Y1(2),Y2(2)
      DIMENSION Q1(2,4)
      DATA ALPHA/.5D0/
      DO 10 I=1,2
      Q1(I,1)=C(I,1)
      Q1(I,2)=C(I,2)-C(I,1)
      Q1(I,3)=C(I,4)-C(I,1)
   10 Q1(I,4)=C(I,1)+C(I,3)-C(I,2)-C(I,4)
       GOTO (1,2,3,4) NA
        GOTO 5
    1   X(1)=1.D0-ZZ
        X(2)=0.D0
        GOTO 5
    2   X(1)=1.D0
        X(2)=1.D0-ZZ
        GOTO 5
    3   X(1)=ZZ
        X(2)=1.D0
        GOTO 5
    4   X(1)=0.
        X(2)=ZZ
    5  CONTINUE
      X(1)=MAX(MIN(X(1),1.D0),0.D0)
      X(2)=MAX(MIN(X(2),1.D0),0.D0)
      DO 100 IT=1,100
       IF(T.LT.1.D-15) THEN
         NA=0
         RETURN
       END IF
       CALL JA1UQ2 (Q1,U,X(1),X(2),U1,0)
       VITESS=SQRT(U1(1)*U1(1)+U1(2)*U1(2))
       IF(VITESS.LT.1.D-10) THEN
         DT=T
       ELSE
         DT=MIN(.3D0/VITESS,T)
       END IF
       DT5=DT*.5
       DTAL=DT5/ALPHA
       NAP=NA
       ZZP=ZZ
       CALL CARQ2C (X,U1,DTAL,Y1,DT1,NA,ZZ,IERR)
        IF(IMPRE.LE.-10)
     + WRITE (NFIMP,789) X,U1,DTAL,Y1,DT1,NA,ZZ,IERR
  789  FORMAT(' X E =',2(E20.14,1X)/
     +        ' VIT =',2(E20.14,1X),
     +        ' DT E =',E20.14/
     +        ' X S =',2(E20.14,1X),' DT S =',E20.14/
     +        ' NA = ',I9,' ZZ = ',E20.14,' IERR = ',I9/)
C C                                     CALL TTTTRA (C,Y1,1)
       IF(IERR.NE.0) RETURN
       IF(NA.GT.0) THEN
         T=T-DT1
        IF(IMPRE.LE.-10)
     + WRITE (NFIMP,*) ' TEMPS =',T
         X(1)=Y1(1)
         X(2)=Y1(2)
         IERR=0
         RETURN
       ELSE
         CALL JA1UQ2 (Q1,U,Y1(1),Y1(2),U2,0)
         U3(1)=(1.0-ALPHA)*U1(1) + ALPHA*U2(1)
         U3(2)=(1.0-ALPHA)*U1(2) + ALPHA*U2(2)
         NA=NAP
         ZZ=ZZP
        IF(IMPRE.LE.-10)
     + WRITE (NFIMP,*) 'NA =',NA,'ZZ ',ZZ
         CALL CARQ2C (X,U3,DT,Y2,DT1,NA,ZZ,IERR)
        IF(IMPRE.LE.-10)
     + WRITE (NFIMP,789) X,U3,DT,Y2,DT1,NA,ZZ,IERR
         T=T-DT1
        IF(IMPRE.LE.-10)
     + WRITE (NFIMP,*) ' TEMPS =',T
C                                     CALL TTTTRA (C,Y2,1)
         IF(IERR.EQ.2) RETURN
         IF (IERR.EQ.1) THEN
           NA=0
           T=T-DTAL
           DTT=MIN(T,DT5)
           CALL CARQ2C(Y1,U2,DTT,X,DT2,NA,ZZ,IERR)
          IF(IMPRE.LE.-10)
     + WRITE (NFIMP,789) Y1,U2,DTT,X,DT2,NA,ZZ,IERR
           T=T-DT2
          IF(IMPRE.LE.-10)
     + WRITE (NFIMP,*) ' TEMPS =',T
C           CALL          TTTTRA2 (C,X,1)
           IF(IERR.NE.0) THEN
             PRINT 1010,X,U2,IERR
 1010        FORMAT(' CARAQ2 : PB  X= ',2(F20.16,1X)/
     +             ' V = ',2(G20.16,1X),' IERR =',I9//' STOP'//)
             IERR=2
             CALL ARRET(85)
             RETURN
           ELSE IF(NA.GT.0) THEN
             IERR=0
             RETURN
           END IF
         ELSE IF(NA.GT.0) THEN
           X(1)=Y2(1)
           X(2)=Y2(2)
           IERR=0
           RETURN
         ELSE
           X(1)=Y2(1)
           X(2)=Y2(2)
         END IF
       END IF
  100 CONTINUE
      IERR=2
      PRINT 1020,C,X,T
 1020 FORMAT(' CARAQ2: CA BOUCLE DANS L''ELEMENT DE COORDONNE :'
     + /4(2(G12.6,1X)/),' 1X = ',F20.16,1X,F20.16,' T= ',E20.14///
     + ' STOP'//)
      CALL ARRET(85)
      END
