      SUBROUTINE UIS_GETXYC(X,Y,C,FLAG,nn)
*---------------------------------------------------------------------*
*     BUT: Saisie d'une position et d'un caractere.                   *
*---------------------------------------------------------------------*
*     PROGRAMMEURS: R.BRIZZI IPN ORSAY  1989                          *
*                   F.HECHT et E.SALTEL  INRIA 1990                   *
*.............................................................. ......*
      IMPLICIT INTEGER (A-Z)
      character*1 flag
      REAL X,Y
      CHARACTER *1 C
      EXTERNAL CROSS_HAIR,KB_AST,BUTTON_AST
      REAL XOLD,YOLD,XNEW,YNEW,XW,YH,TAILLE
      INTEGER *2 NUMOUS
*.....................................................................*
      INCLUDE 'sys$library:uisentry'
      INCLUDE 'sys$library:uisusrdef'
*.....................................................................*
      COMMON /VWS_ID/VD_ID,WD_ID,KB_ID
      COMMON /WWW/XOLD,YOLD,XNEW,YNEW,KTYPE,KEYBUF,XW,YH,TAILLE
*     KTYPE 0 RIEN
*           1 CLAVIER
*           2 SOURIS
*.....................................................................*
*
      STATUS = UIS$GET_VISIBILITY(VD_ID,WD_ID)
      IF (.NOT.STATUS) CALL UIS$POP_VIEWPORT(WD_ID)
      IF ( FLAG.NE.'2') THEN
         CALL UIS$ENABLE_VIEWPORT_KB(KB_ID,WD_ID)
         CALL UIS$ENABLE_KB(KB_ID,WD_ID)
*        CALL UIS$SET_KB_ATTRIBUTES(KB_ID,ENABLE_ITEMS,DISABLE_ITEMS,)
*        AST du clavier
         CALL UIS$SET_KB_AST(KB_ID,KB_AST,,KEYBUF)
      ENDIF
*
      IF ( FLAG.EQ.'3') THEN
         COLOR = 249
         CALL UIS$SET_WRITING_INDEX(VD_ID,0,2,COLOR)
         MODE = UIS$GET_WRITING_MODE(VD_ID,2)
         IF ( MODE.NE.UIS$C_MODE_XOR ) THEN
            CALL UIS$SET_WRITING_MODE(VD_ID,2,2,UIS$C_MODE_XOR)
            MODE = UIS$C_MODE_XOR
         ENDIF
         CALL UIS$SET_POINTER_POSITION(VD_ID,WD_ID,XOLD,YOLD)
*        Affichage initial de la croix a la position courante
         CALL UIS$LINE(VD_ID,2,XOLD-1.,YOLD,XOLD+1.,YOLD)
         CALL UIS$LINE(VD_ID,2,XOLD,YOLD-1.,XOLD,YOLD+1.)
*        Deplacement de la croix (AST-routine)
         CALL UIS$SET_POINTER_AST(VD_ID,WD_ID,CROSS_HAIR,,,,,,,)
      ENDIF
*     AST de la souris
      CALL UIS$SET_BUTTON_AST(VD_ID,WD_ID,BUTTON_AST,,KEYBUF,,,,)
*
      KTYPE = 0
1     CONTINUE
      CALL SYS$HIBER()
      IF ( KTYPE.EQ.0 ) GOTO 1
*
      IF ( KTYPE.EQ.1 ) THEN
         KTYPE = 0
         C = CHAR(KEYBUF)
      ELSEIF ( KTYPE.EQ.2 ) THEN
         KTYPE = 0
         IF ( BTEST(KEYBUF,UIS$V_KEY_DOWN) ) GOTO 1
         CALL UIS$SET_BUTTON_AST(VD_ID,WD_ID)
         NUMOUS = IBITS(KEYBUF,0,15)
         IF     ( NUMOUS.EQ.UIS$C_POINTER_BUTTON_1 ) THEN
                C = CHAR(250)
         ELSEIF ( NUMOUS.EQ.UIS$C_POINTER_BUTTON_2 ) THEN
                C = CHAR(251)
         ELSEIF ( NUMOUS.EQ.UIS$C_POINTER_BUTTON_3 ) THEN
                C = CHAR(252)
         ELSE
                C = CHAR(253)
         ENDIF
      ENDIF
      IF ( FLAG.NE.'2' ) THEN
         CALL UIS$SET_KB_AST(KB_ID,,,)
         CALL UIS$DISABLE_KB(KB_ID,WD_ID)
         CALL UIS$DISABLE_VIEWPORT_KB(WD_ID)
      ENDIF
      IF ( FLAG.EQ.'3' ) THEN
*        Effacement de la croix
         CALL UIS$LINE(VD_ID,2,XNEW-1.,YNEW,XNEW+1.,YNEW)
         CALL UIS$LINE(VD_ID,2,XNEW,YNEW-1.,XNEW,YNEW+1.)
         CALL UIS$SET_POINTER_AST(VD_ID,WD_ID,,,,,,,,)
      ENDIF
      X = XNEW
      Y = YNEW
      END
