      SUBROUTINE TXT3D(ICH,NB,X,Y,Z)
      CHARACTER *(*)ICH
      INTEGER NB
      REAL X,Y,Z
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE LA CHAINE ICH DE NB CARACTERES A LA PROJECTION DE X Y Z
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      COMMON/F3DSRT/PP2(4),PP3(4)
      REAL PP2,PP3
      INTEGER IBID(1),IIDRAW
      REAL BIDON(3)
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
C      
      IF(NB.LE.0)RETURN
      IIDRAW=IDRAW
      CALL DRAW3(-1)
      FCLPP2=.FALSE.
      FCLPP3=.FALSE.
      CALL MOV3TO(X,Y,Z)
      CALL LIN3TO(X,Y,Z)
      CALL DRAW3(IIDRAW)
C      IF(FREJET.OR.FCLPP2.OR.FCLPP3)RETURN
      IF(FREJET)RETURN
      IF(FSTERE)THEN
        CALL LIGH3(-1,ROUGE,-1)
        CALL PERFGN(5,PP2,PP2,BIDON,NB,0,0,IBID,ICH)
        CALL LIGH3(-1,VERT,-1)
        CALL PERFGN(5,PP3,PP3,BIDON,NB,0,0,IBID,ICH)
      ELSE
        CALL PERFGN(5,P2,P2,BIDON,NB,0,0,IBID,ICH)
      ENDIF
      END
