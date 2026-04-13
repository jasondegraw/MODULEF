      SUBROUTINE REFE19(NR)
C ======================================================================
C REFEXX: INFO SUR OBJET
C ======================================================================
C     A.GOLGOLAB
C ======================================================================
C
      COMMON M(1)
      INTEGER NUFEG,NUFEN,NUITEM,ITEARB,NR
      REAL X,Y
      CHARACTER*20 ITEM,CODE,CAR*1
C
      CALL ADDARB(1,'INFO SUR OBJET...')
  508 CONTINUE
      CALL AFFMEN('INFO SUR OBJET')
      CALL AFFMEN('MENU QUITTER')
  502 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*502)
C
      IF ( ITEARB .EQ. 1 .OR. NUFEN .LE. 0 ) THEN
         GOTO 502
      ELSE IF ( CODE .EQ. 'Q' .OR. ITEARB .EQ. 2 ) THEN
         CALL SUBARB(1)
         NR = 0
         RETURN
      ELSE IF ( ITEARB .GT. 2 ) THEN
         CALL SUBARB(1)
         NR = ITEARB - 1
         RETURN
C
      ELSE IF ( CODE .EQ. 'INFP' ) THEN
         CALL REFE02('P',NR,*505)
C
      ELSE IF ( CODE .EQ. 'INFA' ) THEN
         CALL REFE06(M,NR,*505)
C
      ELSE IF ( CODE .EQ. 'INFG' ) THEN
         CALL MESAG0('DESSIN DE REFEXX', 'INFO GENERALE',M)
         GOTO 502
      ELSE
         CALL REFE02('F',NR,*505)
      ENDIF
C
  505 CALL RETOUR(NR,*508)
      END
