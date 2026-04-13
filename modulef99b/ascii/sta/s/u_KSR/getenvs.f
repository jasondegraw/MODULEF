      SUBROUTINE GETENVS(NOM, VAL, LVALAD, LVALTR)
      CHARACTER*(*) NOM, VAL
      INTEGER LVALAD,LVALTR
C GETENV 'SUR' - EXEMPLE :
C     CHARACTER*10 C
C     INTEGER L
C     CALL GETENVS('DISPLAY'//CHAR(0), C, LEN(C), L)
C EN SORTIE, LVALTR EST COMPRIS ENTRE 1 ET LVALAD
C     
                               
      CALL GETENV(NOM(1:LEN(NOM)-1),VAL)
      DO 1 I=LEN(VAL),1,-1
       IF(VAL(I:I).NE.' ') THEN
         LVALTR = I
         IF(LVALTR.GT.LVALAD)THEN
           WRITE (*,*) 'GETENVS : VARIABLE TROP LONGUE :'
           WRITE (*,*) NOM
           WRITE (*,*) VAL
           WRITE (*,*) LVALAD, LVALTR
           CALL TILT
         ENDIF
         RETURN
       ENDIF  
1     CONTINUE      
      IF(LVALTR.LE.0)THEN
        WRITE (*,*) 'GETENVS : VARIABLE NON DEFINIE OU VIDE :'
        WRITE (*,*) NOM
        WRITE (*,*) VAL
        WRITE (*,*) LVALAD, LVALTR
        CALL TILT
      ENDIF
      END
