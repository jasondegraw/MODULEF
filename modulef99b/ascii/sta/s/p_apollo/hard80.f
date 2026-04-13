      SUBROUTINE HARD80(SCALE,namfil)
      CHARACTER NAMFIL*(*)
      INTEGER SCALE
C     FAIT UN HARD_COPY DE L'ECRAN SUR LA VERSATEC V80
C     SCALE=1 IMAGE PETITE SUR V80
C     SCALE=2 IMAGE AYANT LA TAILLE DE L'ECRAN
c
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/gmf.ins.ftn'
      include '/sys/ins/pgm.ins.ftn'
C
C
      INTEGER*2 STREAM,XDIM,YDIM,WPL,SIZE(2),NB_PLAN
      INTEGER*2 BPI
      LOGICAL  BLACK_WHITE
      INTEGER BIT_POINTER,ECRAN,UNIT
      character*4 extend
      integer longg,ist
      external longg
C
C
      BLACK_WHITE=.TRUE.
      IF(SCALE.EQ.1)THEN
        BPI=200
      ELSE
        BPI=100
      ENDIF
      CALL GPR_$INQ_BITMAP(ECRAN,IST)
      CALL GPR_$INQ_BITMAP_DIMENSIONS(ECRAN,SIZE,NB_PLAN,IST)
      CALL GPR_$INQ_BITMAP_POINTER(ECRAN,BIT_POINTER,WPL,IST)
      CALL GETUNF(UNIT,NAMFIL,'.gmf')
      close(unit,status='delete')
      CALL GMF_$OPEN(NAMFIL,INT2(longg(namfil)),GMF_$OVERWRITE,STREAM
     .        ,IST)
      IF(IST.NE.0)THEN
        PRINT*,'HARD_COPY;ERREUR DANS GMF_OPEN DE :',NAMFIL
        CALL TILT
      ENDIF
      XDIM=SIZE(1)
      YDIM=SIZE(2)
 
      CALL GMF_$COPY_PLANE(STREAM,BLACK_WHITE,BPI,BIT_POINTER
     &                                    ,XDIM,YDIM,WPL,IST)
      CALL PRINT_ERROR('GMF_$COPY_PLANE',IST)
 
 
      CALL GMF_$CLOSE(STREAM,IST)
      CALL PRINT_ERROR('GMF_$CLOSE',IST)
      END
