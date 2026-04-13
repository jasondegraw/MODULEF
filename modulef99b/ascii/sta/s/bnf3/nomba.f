      SUBROUTINE NOMBA(X,Y,JJJ,FNP,NC,HX,HY,COSA,SINA)
      CHARACTER*20 M
      CHARACTER*1 M1
C
      IF (NC .EQ. -1) THEN
         IFNP = FNP
         WRITE (M, '(I20)') IFNP
         DO 15 IDEBUT=1,20
          IF(M(IDEBUT:IDEBUT).NE.' ' .AND. M(IDEBUT:IDEBUT).NE.'0')THEN
            GOTO 16
          ENDIF
   15    CONTINUE
         IDEBUT = 20
16       CONTINUE
         IF(IDEBUT.EQ.20.AND.M(IDEBUT:IDEBUT).EQ.'0')THEN
           IDEBUT=IDEBUT-1
           M(IDEBUT:IDEBUT)=M(IDEBUT+1:IDEBUT+1)
           M(IDEBUT+1:IDEBUT+1)=' '
         ENDIF
C
      ELSE
         WRITE (M1, '(I1)') MIN(9,ABS(NC))
         IF (NC .GT. -1) THEN
            WRITE (M, '(F20.' // M1 // ')') FNP
         ELSE
            WRITE (M, '(E20.' // M1 // ')') FNP
         END IF
         DO 35 IDEBUT=1,20
            IF (M(IDEBUT:IDEBUT) .NE. ' ') GO TO 100
   35    CONTINUE
         IDEBUT = 20
      END IF
C
  100 CALL PCARA(X,Y,JJJ,M(IDEBUT:20),21-IDEBUT,HX,HY,COSA,SINA)
      END
