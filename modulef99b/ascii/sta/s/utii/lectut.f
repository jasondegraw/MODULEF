      SUBROUTINE LECTUT(TYPE,MTAB,LTAB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. LECTUT          (FORMAT LIBRE)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     LECTURE D'UN TABLEAU
C
C PARAMETRE D'ENTREE :
C     1. TYPE : TYPE DU TABLEAU A LIRE (VOIR LECTU1)
C     3. LTAB : LONGUEUR DU TABLEAU A LIRE, EN MOTS
C
C PARAMETRE DE SORTIE :
C     2. MTAB : TABLEAU LU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA 954 90 20 POSTE 508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER TYPE,LTAB,MTAB(LTAB)
      CHARACTER*256 CHAINE
      INTEGER I,ICODE,IINFO
      EXTERNAL IINFO
C
C SELECTION SELON LE TYPE DE LA DONNEE A LIRE
      GOTO (100,200,300,400,500,600,700),TYPE
C
C TYPE ERRONE
      WRITE (IINFO('I'),*) '=> TYPE ERRONE =',TYPE
      CALL ARRET(100)
      RETURN
C
C TYPE CORRECT
  100 DO 110 I = 1,LTAB
  110 CALL LIBENT(MTAB(I))
      RETURN
C
  200 DO 210 I = 1,LTAB
  210 CALL LIBRSP(MTAB(I))
      RETURN
C
  300 DO 310 I = 1,LTAB
  310 CALL LIBLOG(MTAB(I))
      RETURN
C
  400 ICODE=0
      CALL LIBCAL(CHAINE,ICODE)
      IF(ICODE.NE.0)CALL TRCHTA(CHAINE,MTAB,LTAB)
      RETURN
C
  500 DO 510 I = 1,LTAB,2
  510 CALL LIBRDP(MTAB(I))
      RETURN
C
  600 DO 610 I = 1,LTAB,2
  610 CALL LIBCSP(MTAB(I))
      RETURN
C
  700 DO 710 I = 1,LTAB,4
  710 CALL LIBCDP(MTAB(I))
      END
