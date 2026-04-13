      SUBROUTINE LIBARG(CMD,ARG,ICODE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. LIBARG          (FORMAT LIBRE)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     LECTURE DE L'ARGUMENT D'UNE COMMANDE
C
C PARAMETRE D'ENTREE
C     CMD     : COMMANDE. SI ELLE NE CONTIENT PAS DE BLANC,
C               L'ARGUMENT EST LU SUR LE FICHIER D'ENTREE.
C               SINON, L'ARGUMENT SUIT LE(S) BLANC(S).
C
C PARAMETRE DE SORTIE
C     ARG     : ARGUMENT LU (ENTIER)
C     ICODE   : 0 SI L'ARGUMENT A VRAIMENT ETE LU
C               1 S'IL Y A EU UNE ERREUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA 954 90 20 POSTE 508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) CMD
      INTEGER ARG,ICODE
      CHARACTER*8 CHAINE
      CHARACTER LIGNE*80,CHACMD*1
      INTEGER ICMD,IDEBUT,IINFO,I
      EXTERNAL IINFO
      ICMD = INDEX(CMD,' ')
  200    ICMD = ICMD + 1
         IF (ICMD.GT.LEN(CMD)) GOTO 900
         IF (CMD(ICMD:ICMD).EQ.' ') GOTO 200
C
         IDEBUT = ICMD
  210    ICMD = ICMD + 1
         IF (ICMD.GT.LEN(CMD)) GOTO 220
         IF (CMD(ICMD:ICMD).NE.' ') GOTO 210
  220    CHAINE = CMD(IDEBUT:ICMD-1)
C
C DECODAGE DE L'ARGUMENT
      READ (UNIT=CHAINE,FMT='(BN,I8)',ERR=900) ARG
      ICODE = 0
      RETURN
C
C ERREUR
  900 WRITE (IINFO('I'),*) 'WARNING LIBCOM : ARGUMENT INCORRECT:'''
     + ,CMD,''' , ON NE FAIT RIEN .'
      WRITE (IINFO('I'),*) ('?',I=1,78)
      END
