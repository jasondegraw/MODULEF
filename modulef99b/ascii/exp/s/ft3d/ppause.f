      SUBROUTINE PPAUSE 
C     SIMULATION D'UNE PAUSE

      INTEGER LECT,IINFO
      EXTERNAL IINFO
      CHARACTER*1 I

      LECT=IINFO('L')
      CALL UPDATE
      CALL WCHARS('.... PAUSE: "Q" --> QUIT; "/" --> TILT;'
     +    // '  "H" --> HARDCOPY; (RC) --> CONTINUE')
      READ(LECT,'(A)')I
      IF(I.EQ.'Q'.OR.I.EQ.'q')THEN
        CALL ENDDEV(0)
        STOP
      ELSEIF(I.EQ.'H'.OR.I.EQ.'h')THEN
        CALL HARDCP(0,0)
      ELSEIF(I.EQ.'/')THEN
        CALL TILT
      ENDIF
      END           
