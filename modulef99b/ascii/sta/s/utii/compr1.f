      SUBROUTINE COMPR1(NUMER,LNUM)
C  ..................................................................
C  COMPR1  . PL. GEORGE  . AOUT 81  .
C  ..........................................................
C  BUT    : DANS UN TABLEAU D ENTIERS POSITIFS  , REPERER LES VALEURS
C           EGALES , LES REMPLACER PAR LA VALEUR - 100
C  ENTREE  :
C   NUMER(.)  : LE TABLEAU A EXPLORER
C   LNUM      : SA LONGUEUR
C  SORTIE  :
C   NUMER(.)  : LE TABLEAU MODIFIE  ( EXPLOITABLE PAR COMPR2 )
C  ..........................................................
      DIMENSION NUMER(*)
      IF ( LNUM .EQ. 1 ) RETURN
      LNUM1 = LNUM - 1
      DO 3 J=1,LNUM1
         JJ = J + 1
         N = NUMER(J)
         DO 1 K=JJ,LNUM
            IF ( N .EQ. -100 ) GO TO 2
            IF ( N .EQ. NUMER(K) ) NUMER(K)= -100
    1    CONTINUE
    2    CONTINUE
    3 CONTINUE
      END
