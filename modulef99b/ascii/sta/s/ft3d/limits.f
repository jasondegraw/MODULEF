      SUBROUTINE LIMITS(I)
      INTEGER I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : MATERIALISE SUR L'ECRAN LA FENETRE AVEC DES LIGNES DE TYPE I
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      LOGICAL FLAG
      INTEGER ISDRAW
      REAL THICKL
C       
      CALL COMMEN('DEBUT LIMITS')
      ISDRAW=IDRAW
      FLAG = FCLIP
      CALL CLIP(.FALSE.)
      CALL DRAW3(I)
        
      THICKL=EPAIS
      CALL THICK(0.5*EPAIS)
      CALL LINSRN(ONTO(1),ONTO(3)+EPAIS*0.1,ONTO(2),ONTO(3)+EPAIS*0.1)
      CALL LINSRN(ONTO(2)-EPAIS*0.1,ONTO(3),ONTO(2)-EPAIS*0.1,ONTO(4))
      CALL LINSRN(ONTO(2),ONTO(4)-EPAIS*0.1,ONTO(1),ONTO(4)-EPAIS*0.1)
      CALL LINSRN(ONTO(1)+EPAIS*0.1,ONTO(4),ONTO(1)+EPAIS*0.1,ONTO(3))
      CALL DRAW3(ISDRAW)
      CALL CLIP(FLAG)
      CALL THICK(THICKL)
      CALL COMMEN('FIN LIMITS')
      END
