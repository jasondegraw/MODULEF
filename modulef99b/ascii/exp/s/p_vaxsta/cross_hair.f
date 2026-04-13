      SUBROUTINE CROSS_HAIR
*---------------------------------------------------------------------
*     BUT: Definir la croix pour les stations de W DIGITAL sous UIS.
*     BUT: VAXStation (DIGITAL) sous UIS.
*---------------------------------------------------------------------
*     PROGRAMMEUR: R.BRIZZI IPN ORSAY  1989
*.....................................................................
      IMPLICIT INTEGER (A-Z)
      REAL XOLD,YOLD,XNEW,YNEW,XW,YH,TAILLE
      INCLUDE 'sys$library:uisentry'
      INCLUDE 'sys$library:uisusrdef'
      COMMON /VWS_ID/VD_ID,WD_ID,KB_ID
      COMMON /WWW/XOLD,YOLD,XNEW,YNEW,KTYPE,KEYBUF,XW,YH,TAILLE
*.....................................................................
*
      STATUS = UIS$GET_POINTER_POSITION(VD_ID,WD_ID,XNEW,YNEW)
*
      IF ( STATUS .AND. (NEW.NE.XOLD .OR. YNEW.NE.YOLD) ) THEN
         MODE = UIS$GET_WRITING_MODE(VD_ID,2)
         IF ( MODE.NE.UIS$C_MODE_XOR ) THEN
            CALL UIS$SET_WRITING_MODE(VD_ID,2,2,UIS$C_MODE_XOR)
            MODE = UIS$C_MODE_XOR
         ENDIF
         CALL UIS$LINE(VD_ID,2,XOLD-1.,YOLD,XOLD+1.,YOLD)
         CALL UIS$LINE(VD_ID,2,XOLD,YOLD-1.,XOLD,YOLD+1.)
*
         CALL UIS$LINE(VD_ID,2,XNEW-1.,YNEW,XNEW+1.,YNEW)
         CALL UIS$LINE(VD_ID,2,XNEW,YNEW-1.,XNEW,YNEW+1.)
         XOLD = XNEW
         YOLD = YNEW
      ENDIF
      KTYPE = 0
      END
