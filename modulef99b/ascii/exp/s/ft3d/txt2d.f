      SUBROUTINE TXT2D(ICH,NB,X,Y)
      CHARACTER ICH*(*)
      INTEGER NB
      REAL X,Y
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE A PARTIR DE X Y LA CHAINE ICH DE NB CARACTERES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER IBID(2)
      REAL BIDON(3)
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)

      IF(NB.LE.0)RETURN
C
C      IIDRAW=IDRAW
C      CALL DRAW3(-1)
C      FCLPP2=.FALSE.
C      CALL LIN2TO(X,Y)
C      CALL DRAW3(IIDRAW)
C      IF(FREJET.OR.FCLPP2)RETURN
      PLAST2(1)=X
      PLAST2(2)=Y
      IF(FCLIP)THEN
        IF(X.GT.WITHN(2).OR.X.LT.WITHN(1))RETURN
        IF(Y.GT.WITHN(4).OR.Y.LT.WITHN(3))RETURN
      ENDIF
      P2(1)=X*MATSCE(1,1)+MATSCE(1,4)
      P2(2)=Y*MATSCE(2,2)+MATSCE(2,4)
      IF(SHNT2)THEN
        CALL ACTIO2(P2(1),P2(2),P2(1),P2(2))
      ELSE
        IF(FSTERE)THEN
          CALL LIGH3(-1,ROUGE,-1)
          CALL PERFGN(5,P2,P2,BIDON,NB,0,0,IBID,ICH)
          CALL LIGH3(-1,VERT,-1)
          CALL PERFGN(5,P2,P2,BIDON,NB,0,0,IBID,ICH)
        ELSE
          CALL PERFGN(5,P2,P2,BIDON,NB,0,0,IBID,ICH)
        ENDIF
      ENDIF
      END
