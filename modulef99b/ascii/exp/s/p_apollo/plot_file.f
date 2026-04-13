      SUBROUTINE PLOT_FILE(NAME)
      CHARACTER*(*)NAME
C
C      EXECUTE         PRF NAME -PLOT
C
C
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/gmf.ins.ftn'
      include '/sys/ins/pgm.ins.ftn'
C
C
      INTEGER IST
      INTEGER*2 STREAM_VECT(1)
      INTEGER*4 ARRAY_PTR_ARG (0:2),PT1
      INTEGER*2 DSARG(11,0:2),NBC
      CHARACTER*20 ARG
      POINTER /PT1/ NBC,ARG
 
      REAL*8 REAL8
C
C                -------------------------------
      PT1 = IADDR (DSARG(1,0))
      ARRAY_PTR_ARG(0)=PT1
      NBC = LEN ('PRF')
      ARG = 'PRF'
      PT1 = IADDR (DSARG(1,1))
      ARRAY_PTR_ARG(1)=PT1
      NBC = LEN (NAME)
      ARG = NAME
      PT1 = IADDR (DSARG(1,2))
      ARRAY_PTR_ARG(2)=PT1
      NBC = LEN ('-PLOT')
      ARG = '-PLOT'
      CALL PGM_$INVOKE('/COM/PRF',INT2(8),INT2(3),ARRAY_PTR_ARG,INT2(0)
     &                ,STREAM_VECT,PGM_$WAIT,REAL8,IST)
      CALL NAME_$DELETE_FILE(NAME,INT2(LEN(NAME)),IST)
      RETURN
      END
