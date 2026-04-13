      SUBROUTINE ECRFIC(NFDATA,IMPRE,NUMOLD,NUML1,NUML2,ITAB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  :  ECRIRE SUR LE FICHIER NFDATA LES LIGNES CHOISIES DANS ITAB
C  ---
C  IN  :
C  --
C  NFDATA  : FICHIER SUR LEQUEL ON ECRIT
C  IMPRE   : IMPRESSION DES LIGNES REPORTEES SI > 0
C  NUMLOLD : PREMIERE LIGNE DANS ITAB
C  NUML1(2) : PREMIERE ET DERNIERE LIGNE A REPORTER
C  ITAB    : TABLEAU CONTENANT LES LIGNES A CHOISIR
C  ...................................................................
C  PL GEORGE . INRIA .  MAI 83  ( UTILE DANS AACNVAPN )
C  ...................................................................
      INTEGER ITAB(20,*)
  100 FORMAT(1X,20A4)
  101 FORMAT(20A4)
      IMPRIM = IINFO('IMPRIMANTE')
      IATAB = 1 + NUML1 - NUMOLD
      NBRE  = NUML2 - NUML1 + 1
      DO 3 J=1,NBRE
           IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100)
     +        (ITAB(I,IATAB+J-1),I=1,19)
           WRITE(NFDATA,101) (ITAB(I,IATAB+J-1),I=1,19)
    3 CONTINUE
      END
