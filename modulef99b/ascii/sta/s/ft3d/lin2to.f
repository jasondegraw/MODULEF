      SUBROUTINE  LIN2TO(X,Y)
      REAL X,Y
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CREE UN SEGMENT DEPUIS LA POSITION COURANTE AU POINT X Y
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER IBID(1)
      REAL BIDON(3)
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
C
      FREJET=.FALSE.
      P1(1)=PLAST2(1)*MATSCE(1,1)+MATSCE(1,4)
      P1(2)=PLAST2(2)*MATSCE(2,2)+MATSCE(2,4)
      P2(1)=X*MATSCE(1,1)+MATSCE(1,4)
      P2(2)=Y*MATSCE(2,2)+MATSCE(2,4)
      PLAST2(1)=X
      PLAST2(2)=Y
      IF(FCLIP)THEN
        CALL SCSO2D(P1,P2,MASQ,FREJET,FCLPP2)
        IF(FREJET)RETURN
      ENDIF
      IF(IDRAW.LT.0)RETURN
      IF(SHNT2)THEN
C       APPEL DE L'ACTION A EFFECTUER PAR L'UTILISATEUR
        CALL ACTIO2(P1(1),P1(2),P2(1),P2(2))
      ELSE
        IF(FSTERE)THEN
          CALL LIGH3(-1,ROUGE,-1)
          CALL PERFGN(4,P1,P2,BIDON,0,0,0,IBID,' ')
          CALL LIGH3(-1,VERT,-1)
          CALL PERFGN(4,P1,P2,BIDON,0,0,0,IBID,' ')
        ELSE
          CALL PERFGN(4,P1,P2,BIDON,0,0,0,IBID,' ')
        ENDIF
      ENDIF
      END
