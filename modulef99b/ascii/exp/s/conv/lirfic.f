      SUBROUTINE LIRFIC(NFIC,IMPRE,NUM1,NUM2,NUML1,NUML2,ITAB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LIRE ET IMPRIMER LES LIGNES NUMEROS NUM1 A NUM2 EN IMPRIMANT
C  ---   LES LIGNES NUMEROS NUML1 A NUML2
C  IN  :
C  --
C  NFIC   : FICHIER SUR LEQUEL ON LIT
C  IMPRE  : IMPRESSION DES LIGNES LUES AVEC LEUR NUMERO SI > 0
C  NUML1 (2) : NUMERO DE LA PREMIERE LIGNE ET DE LA DERNIERE
C  OUT  :
C  ---
C  ITAB   : TABLEAU CONTENANT LES LIGNES LUES
C  ...................................................................
C  PL GEORGE . INRIA . MAI 83   ( APPELLE PAR AACNVAPN )
C  ...................................................................
      INTEGER ITAB(20,*)
  100 FORMAT(20A4)
  200 FORMAT(1X,I4,' : ',20A4)
      IMPRIM = IINFO('IMPRIMANTE')
      DO 1 J=1,NUM1-1
         READ (NFIC,*)
    1 CONTINUE
      NBRE  = NUM2 - NUM1 + 1
      NUM   = NUM1
      DO 3 J=1,NBRE
         READ (NFIC,100) (ITAB(I,J),I=1,20)
         IF (IMPRE .GT. 0 .AND. NUM .GE. NUML1 .AND. NUM .LE. NUML2)
     +      WRITE (IMPRIM,200) NUM,(ITAB(I,J),I=1,20)
         NUM = NUM + 1
    3 CONTINUE
C
      REWIND NFIC
      END
