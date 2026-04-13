      SUBROUTINE CARAQ1 (M,PE,NADJE,IE,DT,X,V,UX)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION M(*),X(2),UX(2),NADJE(4,*),VE(2,9),C(2,4)
      REAL V(2,*)
      INTEGER PE(*),NO(9),NP(4),NR(9)
      COMMON /IMPRES/NFIMP,IMPRE
      IMPSAU=IMPRE
      JE=IE
      NA=0
      IERR=0
      T=DT
      ITER=0
   10 CONTINUE
      IF(IERR.EQ.0) THEN
        KKTER=0
        IMPRE=IMPSAU
      END IF
      ITER=ITER+1
      IF(IMPRE.LE.-10) WRITE (NFIMP,1001) ITER
 1001 FORMAT(///' ITER = ',I9///)
      IF(ITER.GT.1000) THEN
      WRITE (NFIMP, *)' CA BOUCLE DANS CARAQ1 :STOP EH EH'
        CALL ARRET(85)
        STOP
      END IF
      I5=PE(JE)
      IF(IMPRE.LE.-10) WRITE (NFIMP,*) JE
      CALL CLNOPD (M,M,I5,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
C         IF(ITER.EQ.1) CALL TTTTRA (C,X,0)
C         IF(ITER.EQ.1) CALL TTTTI (C,X,T)
      DO 20 I=1,9
       VE(1,I)=-DBLE(V(1,NO(I)))
   20  VE(2,I)=-DBLE(V(2,NO(I)))
       IF(IMPRE.LE.-10) WRITE (NFIMP,*)'IE',IE,'NA E',NA
       CALL CARAQ2 (C,X,ZZ,VE,T,NA,IERR)
       IF(IMPRE.LE.-10) WRITE (NFIMP,*)
     +   'JE ',JE,'ZZ',ZZ,'NA S =  ',NA,' IERR',IERR
C                            CALL TTTTRA (C,X,1)
C                             CALL TTTT (C,X,T)
C         FNP=JE
C       CALL NOMBA (0.,0.,2,FNP,-1,.1,.1 ,1.,0.)
C                            CALL TTTTRA (C,X,0)
       IF(IERR.EQ.2)  THEN
         WRITE (NFIMP, *) ' CARAQ1: ERREUR D''ARRONDIE'
         CALL ARRET(85)
         STOP
       ELSE IF (IERR.EQ.1) THEN
         KKTER=KKTER+1
         IF(KKTER.GT.4) THEN
           WRITE (NFIMP,1002) IE,NA,ZZ,VE,C
 1002 FORMAT(' CARAQ1: CA BLOQUE ELEMENT NO ',I10,' NA ',I9/
     +       ' ZZ = ',F20.16,9(' VX = ',E22.16,' VY = ',E22.16/),
     +       4(' CX = ',E22.16,' CY = ',E22.16/))
           IMPRE=-10
         END IF
         IF(KKTER.GE.10) THEN
           CALL ARRET(85)
           STOP
         END IF
       ELSE IF(NA.EQ.0) THEN
         CALL JA1UQ2(C,VE,X(1),X(2),UX,1)
         UX(1)=-UX(1)
         UX(2)=-UX(2)
         RETURN
        END IF
        KE=NADJE(NA,JE)
        IF(IMPRE.LE.-10) WRITE (NFIMP,*) 'NADJ(NA,JE)',NADJE(NA,JE)
        IF(KE.EQ.0) THEN
          CALL JA1UQ2(C,VE,X(1),X(2),UX,1)
          UX(1)=-UX(1)
          UX(2)=-UX(2)
C         CALL ANMODE
      IF(IMPRE.LE.-10) WRITE (NFIMP,*)
     +  ' SORTIE SUR LA FRONTIERE ','JE',JE,'NA',NA,ITER,UX
         RETURN
        END IF
        DO 30 I=1,4
         IF(NADJE(I,KE).NE.JE) GOTO 30
         NA=I
         JE=KE
         GOTO 10
   30   CONTINUE
        CALL ARRET(85)
        STOP
        END
