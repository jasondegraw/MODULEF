      SUBROUTINE  LIN3TO(X,Y,Z)
      REAL X,Y,Z
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CREE UN SEGMENT DE LA POSITION COURANTE AU POINT X Y Z
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      COMMON/F3DSRT/PP2(4),PP3(4)
      REAL PP2,PP3,CC1,CC2,A,B
C
      INTEGER IBID(1),I
      REAL BIDON(3),PP1(4)
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
C
      FREJET=.FALSE.
      DO 5 I=1,3
        P1(I)=PLAST(I)
5     CONTINUE
      PLAST(1)=X
      PLAST(2)=Y
      PLAST(3)=Z
      P2(1)=X
      P2(2)=Y
      P2(3)=Z
      P1(4)=1.
      P2(4)=1.
      IF(.NOT.(FPERS.OR.(FCLIP3.AND.FPERS).OR.SHNT3))THEN
C       PAS DE PERSPECTIVE ET PAS DE CLIP3 ET PAS DE SHUNT3
        CALL TRSFO1(P1,M1)
        CALL TRSFO1(P2,M1)
      ELSE
C       PERSPECTIVE ET/OU (CLIP3 OU PAS CLIP3) ET/OU SHUNT3
        CALL TRSFO1(P1,M2)
        CALL TRSFO1(P2,M2)
        IF(FCLIP3.AND.FPERS)THEN
C         CLIP3 ET/OU PERSPECTIVE OU/ET SHUNT3
          A=WITHN3(3)
          B=WITHN3(4)
          P1(1)=P1(1)/A
          P1(2)=P1(2)/B
          P2(1)=P2(1)/A
          P2(2)=P2(2)/B
C        ON INVERSE LA COORDONNEE EN Z CAR LE CLIPPING DECOUPE POUR Z>0
C         ET ICI Z EST <0
          P1(3)=-P1(3)
          P2(3)=-P2(3)
          CALL SCSO3D(P1,P2,WITHN3,FCLIPZ,FREJET,FCLPP3)
          P1(3)=-P1(3)
          P2(3)=-P2(3)
          IF (FREJET)RETURN
          IF(FPERS)THEN
C         PERSPECTIVE ET CLIP3
            P1(1)=P1(1)*A/(-P1(3))
            P1(2)=P1(2)*B/(-P1(3))
            P2(1)=P2(1)*A/(-P2(3))
            P2(2)=P2(2)*B/(-P2(3))
          ELSE
C           PAS PERSPECTIVE ET CLIP3
            P1(1)=P1(1)*A
            P1(2)=P1(2)*B
            P2(1)=P2(1)*A
            P2(2)=P2(2)*B
          ENDIF
        ELSEIF(FPERS)THEN
C         PERSPECTIVE ET PAS CLIP3
          P1(1)=P1(1)/(-P1(3))
          P1(2)=P1(2)/(-P1(3))
          P2(1)=P2(1)/(-P2(3))
          P2(2)=P2(2)/(-P2(3))
        ENDIF
        IF(SHNT3.AND.(IDRAW.GE.0))THEN
C         APPEL DE L'ACTION A EFFECTUER PAR L'UTILISATEUR
          CALL ACTIO3(P1(1),P1(2),P1(3),P2(1),P2(2),P2(3))
          RETURN
        ENDIF
        CALL TRSFO1(P1,M1)
        CALL TRSFO1(P2,M1)
      ENDIF
      IF(FCLIP)THEN
        CALL SCSO2D(P1,P2,MASQ,FREJET,FCLPP2)
        IF(FREJET)RETURN
      ENDIF
      IF(FSTERE)THEN
        IF(WITHN(1)-WITHN(2).NE.0.)THEN
          A=(ONTO(1)-ONTO(2))/(WITHN(1)-WITHN(2))
        ELSE
          CALL BUG3D(16)
          A=ONTO(1)-ONTO(2)
        ENDIF
        IF(FPERS)THEN
          CC1=(A*ECART)/P1(3)
          CC2=(A*ECART)/P2(3)
        ELSE
          CC1=A*ECART
          CC2=CC1
        ENDIF
        CALL LIGH3(-1,ROUGE,-1)
        PP1(1)=P1(1)-CC1
        PP1(2)=P1(2)
        PP1(3)=P1(3)
        PP1(4)=P1(4)
        PP2(1)=P2(1)-CC2
        PP2(2)=P2(2)
        PP2(3)=P2(3)
        PP2(4)=P2(4)
C       POUR NE PAS TRACE (ON FAIT QUAND MEME LES CALCULS A CAUSE DU C
C       TEXTE
        IF(IDRAW.GE.0)THEN
          CALL PERFGN(4,PP1,PP2,BIDON,0,0,0,IBID,' ')
        ENDIF
        CALL LIGH3(-1,VERT,-1)
        PP1(1)=P1(1)+CC1
        PP1(2)=P1(2)
        PP1(3)=P1(3)
        PP1(4)=P1(4)
        PP3(1)=P2(1)+CC2
        PP3(2)=P2(2)
        PP3(3)=P2(3)
        PP3(4)=P2(4)
C       POUR NE PAS TRACE (ON FAIT QUAND MEME LES CALCULS A CAUSE DU
C       TEXTE
        IF(IDRAW.GE.0)THEN
          CALL PERFGN(4,PP1,PP3,BIDON,0,0,0,IBID,' ')
        ENDIF
      ELSE
C       POUR NE PAS TRACE (ON FAIT QUAND MEME LES CALCULS A CAUSE DU
C       TEXTE
        IF(IDRAW.GE.0)THEN
          CALL PERFGN(4,P1,P2,BIDON,0,0,0,IBID,' ')
        ENDIF
      ENDIF
      END
