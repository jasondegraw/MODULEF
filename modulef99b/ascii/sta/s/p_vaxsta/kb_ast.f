      SUBROUTINE KB_AST
*---------------------------------------------------------------------
*     BUT: Saisie d'un caractere.
*     BUT: VAXStation (DIGITAL) sous UIS.
*---------------------------------------------------------------------
*     PROGRAMMEURS: R.BRIZZI IPN ORSAY  1989
*                   F.HECHT et E.SALTEL  INRIA 1990
*.....................................................................
      IMPLICIT INTEGER (A-Z)
      REAL XOLD,YOLD,XNEW,YNEW,XW,YH,TAILLE
      INCLUDE 'sys$library:uisentry'
      INCLUDE 'sys$library:uisusrdef'
      COMMON /VWS_ID/VD_ID,WD_ID,KB_ID
      COMMON /WWW/XOLD,YOLD,XNEW,YNEW,KTYPE,KEYBUF,XW,YH,TAILLE
*     KTYPE 0 RIEN
*           1 CLAVIER
*           2 SOURIS
*.....................................................................
      KTYPE = 1
      CALL SYS$WAKE(,)
      END
