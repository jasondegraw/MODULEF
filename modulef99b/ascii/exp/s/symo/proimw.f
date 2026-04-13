      SUBROUTINE PROIMW(M,LM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INTERROGER LA BASE DES PROCEDURES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C  ...................................................................
      INTEGER M(LM)
      CHARACTER COMMAN*5,KINFO*80
C
      ILANG  = IINFO('LANGUE')
      NFIC = 29
      CALL TRUNIT(NFIC)
      CALL CATOUA(NFIC,KINFO('PROC'),ICODE)
      IF (ICODE.NE.0) THEN
         CALL CATERR(ICODE)
         STOP
      END IF
      CALL PROIMN(1,M)
      LMAX = 0
C
  100 WRITE (*,1000)
  110 READ (*,'(A)') COMMAN
      IF (COMMAN .EQ. ' ') GOTO 110
C
      IF (COMMAN .EQ. '?') THEN
         WRITE (*,2000)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'BB') THEN
         IPRNM = 1
         CALL CATXL('NMPR',M(IPRNM),LM-IPRNM+1,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRAP = IPRNM + LPRNM
         CALL CATXL('PRAP',M(IPRAP),LM-IPRAP+1,LPRAP,ICODE)
         IF (ICODE.NE.0) GOTO 900
         INMBI = IPRAP + LPRAP
         CALL CATXL('NMBI',M(INMBI),LM-INMBI+1,LNMBI,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRBI = INMBI + LNMBI
         CALL CATXL('PRBI',M(IPRBI),LM-IPRBI+1,LPRBI,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IBIBI = IPRBI + LPRBI
C        CALL CATXL('BIBI', ...) EST EFFECTUE PAR PROBB
         LBIBI2 = LNMBI / 2
         LMAX = MAX(LMAX, IBIBI+ LBIBI2*LBIBI2 -1)
         CALL PROBB(M(IPRNM),LPRNM,M(IPRAP),LPRNM/2,LPRNM/2,
     +   M(INMBI),LNMBI,M(IPRBI),LPRBI,M(IBIBI),LBIBI2)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'G') THEN
         CALL CATXL('GENE',M,LM,LGENE,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, LGENE)
         WRITE (*,3000) (M(I),I=1,LGENE)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'LC') THEN
         IEXNM = 1
         CALL CATXL('NMCO',M(IEXNM),LM-IEXNM+1,LEXNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IEXLG = IEXNM + LEXNM
         CALL CATXL('LGCO',M(IEXLG),LM-IEXLG+1,LEXLG,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, IEXLG+LEXLG-1)
         CALL PROLC(M(IEXNM),LEXNM,M(IEXLG),LEXLG)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'NB') THEN
         CALL CATXL('NMBI',M,LM,LBINM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, LBINM)
         CALL PROIMT(M,LBINM)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'NC') THEN
         CALL CATXL('NMCO',M,LM,LEXNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, LEXNM)
         CALL PROIMT(M,LEXNM)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'NP') THEN
         CALL CATXL('NMPR',M,LM,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, LPRNM)
         CALL PROIMT(M,LPRNM)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'PA') THEN
         IPRNM = 1
         CALL CATXL('NMPR',M(IPRNM),LM-IPRNM+1,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRPR = IPRNM + LPRNM
         CALL CATXL('PRAP',M(IPRPR),LM-IPRPR+1,LPRPR,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, IPRPR+LPRPR-1)
         IF (ILANG .EQ. 1) THEN
           CALL PROPC('PROCEDURE','PROCEDURE',M(IPRNM),LPRNM
     +    ,M(IPRNM),LPRNM,M(IPRPR),LPRNM/2,LPRNM/2)
         ELSE
           CALL PROPC('PROCEDURE','LA PROCEDURE',M(IPRNM),LPRNM
     +    ,M(IPRNM),LPRNM,M(IPRPR),LPRNM/2,LPRNM/2)
         END IF
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'PB') THEN
         IPRNM = 1
         CALL CATXL('NMPR',M(IPRNM),LM-IPRNM+1,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IBINM = IPRNM + LPRNM
         CALL CATXL('NMBI',M(IBINM),LM-IBINM+1,LBINM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRBI = IBINM + LBINM
         CALL CATXL('PRBI',M(IPRBI),LM-IPRBI+1,LPRBI,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, IPRBI+LPRBI-1)
         CALL PROPB(M(IPRNM),LPRNM,M(IBINM),LBINM,M(IPRBI),LPRBI)
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'PC') THEN
         IPRNM = 1
         CALL CATXL('NMPR',M(IPRNM),LM-IPRNM+1,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IEXNM = IPRNM + LPRNM
         CALL CATXL('NMCO',M(IEXNM),LM-IEXNM+1,LEXNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPREX = IEXNM + LEXNM
         CALL CATXL('PRCO',M(IPREX),LM-IPREX+1,LPREX,ICODE)
         IF (ICODE.NE.0) GOTO 900
         LMAX = MAX(LMAX, IPREX+LPREX-1)
         IF (ILANG .EQ. 1) THEN
          CALL PROPC('COMMON','COMMON',M(IPRNM),LPRNM,M(IEXNM),LEXNM,
     +     M(IPREX),LPRNM/2,LEXNM/2)
         ELSE
          CALL PROPC('COMMON','LE COMMON',M(IPRNM),LPRNM,M(IEXNM),LEXNM,
     +     M(IPREX),LPRNM/2,LEXNM/2)
         ENDIF
         GOTO 100
C
      ELSE IF (COMMAN .EQ. 'P*') THEN
         IPRNM = 1
         CALL CATXL('NMPR',M(IPRNM),LM-IPRNM+1,LPRNM,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRAP = IPRNM + LPRNM
         CALL CATXL('PRAP',M(IPRAP),LM-IPRAP+1,LPRAP,ICODE)
         IF (ICODE.NE.0) GOTO 900
         INMBI = IPRAP + LPRAP
         CALL CATXL('NMBI',M(INMBI),LM-INMBI+1,LNMBI,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPRBI = INMBI + LNMBI
         CALL CATXL('PRBI',M(IPRBI),LM-IPRBI+1,LPRBI,ICODE)
         IF (ICODE.NE.0) GOTO 900
         IPILE = IPRBI + LPRBI
         LPILE = 32
         ITRAV = IPILE + LPILE
         LTRAV = LPRNM / 2
         LMAX = MAX(LMAX, ITRAV+LTRAV-1)
         CALL PROFER(M(IPRNM),LPRNM,M(IPRAP),LPRNM/2,LPRNM/2,
     +   M(INMBI),LNMBI,M(IPRBI),LPRBI,M(IPILE),LPILE,M(ITRAV),LTRAV)
         GOTO 100
C
      ELSE IF (COMMAN.EQ.'Q' .OR. COMMAN.EQ.'F') THEN
         WRITE (*,4000) LMAX,LM
         CALL CATERR(ICODE)
         CALL CATFER
         RETURN
C
C COMMANDE INCONNUE
      ELSE
         WRITE (*,5000) COMMAN
         GOTO 100
      END IF
C
C ERREUR CAT
  900 CALL CATERR(ICODE)
      GOTO 100
C
C1000 FORMAT(/' **** COMMAND    ( OR ? = HELP ) ? ')                    #GB
C2000 FORMAT (/                                                         #GB
C    +  ' BB   : RELATIONS LIBRARIES <--> LIBRARIES'/                   #GB
C    +  ' F    : END (SAME AS Q)'/                                      #GB
C    +  ' G    : GENERAL'/                                              #GB
C    +  ' LC   : LENGTH OF A COMMON'/                                   #GB
C    +  ' NB   : NAMES OF LIBRARIES'/                                   #GB
C    +  ' NC   : NAMES OF COMMONS'/                                     #GB
C    +  ' NP   : NAMES OF PROCEDURES'/                                  #GB
C    +  ' PA   : RELATIONS PROCEDURES <--> CALLED PROCEDURES'/          #GB
C    +  ' PB   : RELATIONS PROCEDURES <--> LIBRARIES'/                  #GB
C    +  ' PC   : RELATIONS PROCEDURES <--> COMMONS'/                    #GB
C    +  ' P*   : CLOSURE OF CALLED PROCEDURES'/                         #GB
C    +  ' Q    : QUIT THE PROGRAMM (SAME AS F)')                        #GB
C3000 FORMAT (/' DATE  : ',2A4/' TIME  : ',2A4)                         #GB
C4000 FORMAT (' NUMBER OF WORDS USED : ',I12,' /',I12)                  #GB
C5000 FORMAT (' COMMAND UNKNOWN : ',A)                                  #GB
C
 1000 FORMAT(/' **** COMMANDE   ( OU ? = AIDE ) ? ')                    #F
 2000 FORMAT (/                                                         #F
     +  ' BB   : RELATIONS BIBLIOTHEQUES <--> BIBLIOTHEQUES'/           #F
     +  ' F    : FINIR (IDENTIQUE A Q)'/                                #F
     +  ' G    : GENERALITES'/                                          #F
     +  ' LC   : LONGUEUR D''UN COMMON'/                                #F
     +  ' NB   : NOMS DES BIBLIOTHEQUES'/                               #F
     +  ' NC   : NOMS DES COMMONS'/                                     #F
     +  ' NP   : NOMS DES PROCEDURES'/                                  #F
     +  ' PA   : RELATIONS ENTRE PROCEDURES ET PROCEDURES'/             #F
     +  ' PB   : RELATIONS ENTRE PROCEDURES ET BIBLIOTHEQUES'/          #F
     +  ' PC   : RELATIONS ENTRE PROCEDURES ET COMMONS'/                #F
     +  ' P*   : FERMETURE TRANSITIVE DES PROCEDURES APPELEES'/         #F
     +  ' Q    : QUITTER LE PROGRAMME (IDENTIQUE A F)')                 #F
 3000 FORMAT (/' DATE  : ',2A4/' HEURE : ',2A4)                         #F
 4000 FORMAT (' NOMBRE DE MOTS UTILISES : ',I12,' /',I12)               #F
 5000 FORMAT (' COMMANDE INCONNUE : ',A)                                #F
C
      END
