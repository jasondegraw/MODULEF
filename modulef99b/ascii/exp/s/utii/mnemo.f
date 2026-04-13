       FUNCTION MNEMO(NUMERO,MNEMON,CODE)
C **********************************************************************
C    BUT : FOURNIR LA CORRESPONDANCE ENTRE UN NUMERO ET SON MNEMONIQUE
C    -----
C          MNEMO RETOURNE TOUJOURS LE MNEMONIQUE CODE DANS UN ENTIER
C **********************************************************************
C   EN ENTREE :
C  -----------  CODE = 0 A PARTIR DE NUMERO ON RETOURNE MNEMO
C                    = -1 IMPRESSION DES MNEMONIQUES
C                    SINON ----------- MNEMO  ----------- NUMERO
C   EN SORTIE :
C   ----------  NUMERO OU MNEMO SUIVANT CODE
C               NUMERO = NUMERO DU MNEMONIQUE MNEMO
C               MNEMO  = MNEMONIQUE ASSOCIE A NUMERO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER   INRIA 1987
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBRE = 26)
      INTEGER CODE
      CHARACTER*4 MNEM(NBRE),MNEMON
      DATA MNEM/'VN  ','DX  ','DY  ','DZ  ','DTG ','DN  ',
     +          'DDXX','DDYY','DDZZ','DDXY','DDYZ','DDZX','DDTG',
     +          'DDNN','DDTN','DLSP','IADN','TRAN','ITI1','ITI2',
     +          'ITI3','ITI4','ROTX','ROTY','PHIE','PRES'/
C
 100  FORMAT('  ** WARNING MNEMO : MNEMONIQUE ', A4,' INCONNUE !')      #F
  80  FORMAT(' ***  LISTE DES MNEMONIQUES ***')                         #F
  90  FORMAT(10X,A4)                                                    #F
C
C100  FORMAT('  ** WARNING MNEMO : MNEMONIC ', A4,' UNKNOWN !')         #GB
C80   FORMAT(' ***  NAME OF THE MNEMONICS ***')                         #GB
C90   FORMAT(10X,A4)                                                    #GB
C
      MNEMO = 0
      IF (CODE .EQ. 0) THEN
        MNEMON = MNEM(NUMERO)
      ELSE IF (CODE .EQ. -1) THEN
C
C       IMPRESSION DES MNEMONIQUES
C
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,80)
        DO 5 I = 1 , NBRE
          WRITE(IMPRIM,90) MNEM(I)
    5   CONTINUE
        RETURN
      ELSE
        DO 10 I = 1 , NBRE
          IF (MNEM(I) .EQ. MNEMON ) GOTO 20
   10   CONTINUE
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,100)  MNEMON
        RETURN
   20   CONTINUE
        NUMERO = I
      ENDIF
      MNEMO = ICHAR4(MNEMON)
      END
