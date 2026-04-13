      SUBROUTINE GDDMSG(CODOP,MESSAGE,IVALUE,RVALUE,CVALUE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : ENVOIER UN MESSAGE AU TERMINAL AVEC GDDM
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER CODOP,IVALUE
      REAL RVALUE
      CHARACTER*(*) MESSAGE,CVALUE*1,FVALUE*10,HELP*73(4),MSG*73
 
      INTEGER BLU/1/,RED/2/,PINK/3/,GREEN/4/,CYAN/5/,YELLOW/6/,WHITE/7/
      INTEGER NORMAL/1/,BRIGHT/2/,BLACK/0/,REVERSE/2/
*CSTROKE :  BUTTON=Start/Stop input  D=Discard  R=Restart  E=End  N=Next
*CSTROKE :  K=Stroke   S=Show  Q=Query                            N=Next
* STROKE :  BUTTON=Input  D=Discard  R=Restart  E=End             N=Next
* STROKE :  K=Cstroke  S=Show  Q=Query                            N=Next
      DATA HELP(1)/' CSTROKE :  BUTTON=Start/Stop input  D=Discard  R=Re
     .start  E=End  N=Next '/
      DATA HELP(2)/' CSTROKE :  K=Stroke   S=Show  Q=Query
     .              N=Next '/
      DATA HELP(3)/'  STROKE :  BUTTON=Input  D=Discard  R=Restart  E=En
     .d             N=Next '/
      DATA HELP(4)/'  STROKE :  K=Cstroke  S=Show  Q=Query
     .              N=Next '/
 
      GOTO(1,2,3,4,5,6,7,8,9,10,11),CODOP
        PRINT*,'GDDMSG: CODOP INCONNU',CODOP
      RETURN
    1 CONTINUE
      NROWS = IVALUE
*     ---- Define alphanumeric field -----------------------------------
*          MODE  area
      CALL ASDFLD(1,1,1,1,7,2)
      CALL ASFINT(1,BRIGHT)
      CALL ASFCOL(1,RED)
*          HELP  area
      CALL ASDFLD(2,1,8,1,73,2)
      CALL ASFINT(2,BRIGHT)
      CALL ASFCOL(2,WHITE)
*          QUESTION area
C     CALL ASDFLD(3,2,1,1,24,2)
C     CALL ASFINT(3,BRIGHT)
C     CALL ASFCOL(3,YELLOW)
*          INPUT  area
C     CALL ASDFLD(4,2,25,1,10,0)
C     CALL ASFINT(4,BRIGHT)
C     CALL ASFCOL(4,CYAN)
*     GO TO 10
      RETURN
    2 CONTINUE
      CALL ASCPUT(1, 7,' INPUT ')
      RETURN
    3 CONTINUE
      IHELP = 1
      I2HLP = 1
      CALL ASCPUT(2,73,HELP(IHELP))
      RETURN
    4 CONTINUE
      IHELP = 3
      I2HLP = 1
      CALL ASCPUT(2,73,HELP(IHELP))
      RETURN
    5 CONTINUE
      MSG = MESSAGE
      CALL ASCPUT(2,30,MSG)
      RETURN
    6 CONTINUE
      MSG = MESSAGE
      CALL ASCPUT(3,24,MSG)
      CALL ASCPUT(4,10,'          ')
      CALL ASFCUR(4,1,1)
      CALL ASREAD(U,U,U)
      CALL ASCGET(4,10,FVALUE)
      CALL ASCPUT(4,10,'          ')
      READ(FVALUE,*) IVALUE
      RETURN
    7 CONTINUE
      MSG = MESSAGE
      CALL ASCPUT(3,24,MSG)
      CALL ASCPUT(4,10,'          ')
      CALL ASFCUR(4,1,1)
      CALL ASREAD(U,U,U)
      CALL ASCGET(4,10,FVALUE)
      CALL ASCPUT(4,10,'          ')
      READ(FVALUE,*) RVALUE
      RETURN
    8 CONTINUE
      MSG = MESSAGE
      CALL ASCPUT(3,24,MSG)
      CALL ASCPUT(4,10,'          ')
      CALL ASFCUR(4,1,1)
      CALL ASREAD(U,U,U)
      CALL ASCGET(4,10,FVALUE)
      CALL ASCPUT(4,10,'          ')
      CVALUE = FVALUE(1:1)
      RETURN
    9 CONTINUE
      IF(I2HLP.EQ.0) THEN
         I2HLP = 1
         CALL ASCPUT(2,73,HELP(IHELP))
      ELSEIF(I2HLP.EQ.1) THEN
         I2HLP = 0
         CALL ASCPUT(2,73,HELP(IHELP+1))
      ENDIF
      RETURN
   10 CONTINUE
*     CALL ASCPUT(1, 0,'')
*     CALL ASCPUT(2, 0,'')
      CALL ASFCLR(2)
      RETURN
   11 CONTINUE
      IF(I2HLP.EQ.0) THEN
         CALL ASCPUT(2,73,HELP(IHELP+1))
      ELSEIF(I2HLP.EQ.1) THEN
         CALL ASCPUT(2,73,HELP(IHELP))
      ENDIF
      END
