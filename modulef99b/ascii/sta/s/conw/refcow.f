      SUBROUTINE REFCOW(DESREF,NBDES,NBCOU,NFDATA,SAVE,IBACK)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DESCRIPTION DES TRANSFERTS DE REFERENCES POUR MA23XX
C ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE / SORTIE :
C     DESREF: TABLEAU CONTENANT LA DESCRIPTION
C     NBDEF : NOMBRE DE DESCRIPTIONS DONNEES
C     NBCOU : NOMBRE DE COUCHE DE LA PIECE
C     NFDATA : NUMERO D'UNITE LOGIQUE DU FICHIER DE SAUVEGARDE
C     SAVE = .TRUE. SI IL FAUT SAUVER
C REMARQUE :
C     DESREF(1,I) = NUMERO DE LA SECTION INFERIEURE
C     DESREF(2,I) = NUMERO DE LA SECTION SUPERIEURE
C     DESREF(3,I) = TYPE DE TRANSFERT
C                 = 1 SD --> SD
C                 = 2 SD --> FACES OU ARETE (PARALLELE)
C                 = 3 ARETE --> FACE  NORMALE
C                 = 4 ARETE --> ARETE PARALLELE
C                 = 5 ARETE --> FACE NORMALE & ARETE PARALLELE
C                 = 6 POINT --> ARETE NORMALE
C                 = 7 POINT --> POINT
C                 = 8 POINT --> ARETE NORMALE & POINT
C                 = 10 SD --> FACE, ARETES ET POINTS
C                 = 0 TOUS LES ITEMS DES EXTREMITES
C                 =-1 TOUS LES ITEMS CREES VERTICALEMENT
C     DESREF(4,I) = NUMERO A TESTER POUR DECLENCHER LE PROCESSUS
C     DESREF(5,I) = NUMERO A AFFECTER
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ARDESHIR GOLGOLAB    INRIA 1988
C               TECHSONIC                  1994  TEL : 93 74 94 71
C .....................................................................
      INTEGER DESREF(5,*)
      CHARACTER*100 REP,TYPE*4
      LOGICAL SAVE

      IMPRIM = IINFO('I')
C
      IF (SAVE) WRITE(IMPRIM,100)
    1 IF (SAVE) WRITE(IMPRIM,102)
      CALL LIBMAJ(REP)
      CALL CORREC(REP)
      TYPE = REP(1:4)
C
      IF ( TYPE.EQ.'SDSD' .OR. TYPE.EQ.'SDFA' .OR. TYPE.EQ.'ARFA'
     +.OR. TYPE.EQ.'ARAR' .OR. TYPE.EQ.'ARAF' .OR. TYPE.EQ.'POAR'
     +.OR. TYPE.EQ.'POPO' .OR. TYPE.EQ.'POPA' .OR. TYPE.EQ.'FASU'
     +.OR. TYPE.EQ.'FAIN' .OR. TYPE.EQ.'GLOB'
     +.OR. TYPE.EQ.'SDFP' .OR. TYPE.EQ.'SDPA' 
     +.OR. TYPE.EQ.'SDPO') THEN
C
         IF ( TYPE .EQ. 'FASU' ) THEN
            I1   = NBCOU
            I2   = NBCOU
            NBRE  = 1
C            INDIC = 1
            GO TO 3
         ELSE IF ( TYPE .EQ. 'FAIN' ) THEN
            I1   = 0
            I2   = 0
            NBRE  = 1
C            INDIC = 1
            GO TO 3
         ENDIF
C
   2     IF ( SAVE ) WRITE(IMPRIM,210)
         IF ( SAVE ) WRITE(IMPRIM,212)
         IER = 0
         CALL LIBENT(I1)
         IF ( I1 .LT. 0 .OR. I1 .GT. NBCOU ) THEN
            IF (SAVE) WRITE(IMPRIM,320) NBCOU
            IER = 1
         ENDIF
         CALL LIBENT(I2)
         IF ( I2 .LT. I1 ) THEN
            IF (SAVE) WRITE(IMPRIM,322)
            IER = 1
         ELSE IF ( I2 .GT. NBCOU ) THEN
            IF (SAVE) WRITE(IMPRIM,320) NBCOU
            IER = 1
         ENDIF
         IF ( IER .EQ. 1 ) GO TO 2
         IF ( TYPE .EQ. 'GLOB' ) GOTO 3
         IF ( SAVE ) THEN
            WRITE (IMPRIM,213)
            CALL LIBENT(NBRE)
         ELSE
            NBRE = 1
         END IF
    3    CONTINUE
         NBDES    = NBDES + 1
         DESREF(1,NBDES) = I1
         DESREF(2,NBDES) = I2
C
      ELSE IF ( TYPE(1:3) .EQ. 'FIN' .OR. TYPE(1:1) .EQ. 'F' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,424) REP
         RETURN
      ELSE IF ( REP(1:11) .EQ. 'ANNULE_TOUT' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,424) REP
         NBDES = 0
         IF (SAVE) WRITE(IMPRIM,106)
         GOTO 1
      ELSE IF ( REP(1:6) .EQ. 'ANNULE' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,424) REP
         NBDES = MAX(0,NBDES-1)
         IF (SAVE) WRITE(IMPRIM,106)
         GOTO 1
      ELSE IF ( REP(1:4) .EQ. 'HELP' ) THEN
         L = LENSTR(REP)
         IF ( L .EQ. 4 ) THEN
            CALL HELP('H','MA23XX','REFERENCE',*1)
         ELSE IF ( L .GE. 6 ) THEN
            CALL HELP('H','MA23XX',REP(6:L),*1)
         ELSE
            GOTO 1
         ENDIF
      ELSE
         IF (SAVE) WRITE(IMPRIM,502)
         GOTO 1
      ENDIF
C
      IF ( TYPE .EQ. 'SDSD' ) THEN
         I = 1
      ELSE IF ( TYPE.EQ.'SDFA' ) THEN
         I = 2
      ELSE IF ( TYPE.EQ.'SDFP' ) THEN
         I = 10
      ELSE IF ( TYPE.EQ.'SDPA' ) THEN
         I = 11
      ELSE IF ( TYPE.EQ.'SDPO' ) THEN
         I = 12
      ELSE IF ( TYPE .EQ. 'ARFA' ) THEN
         I = 3
      ELSE IF ( TYPE .EQ. 'ARAR' ) THEN
         I = 4
      ELSE IF ( TYPE .EQ. 'ARAF' ) THEN
         I = 5
      ELSE IF ( TYPE .EQ. 'POAR' ) THEN
         I = 6
      ELSE IF ( TYPE .EQ. 'POPO' ) THEN
         I = 7
      ELSE IF ( TYPE .EQ. 'POPA' ) THEN
         I = 8
      ELSE IF ( TYPE(1:2) .EQ. 'FA' ) THEN
         I = 0
      ELSE IF ( TYPE .EQ. 'GLOB' ) THEN
         I = -1
      ELSE
         CALL TILT
      ENDIF
      DESREF(3,NBDES) = I
C
      IF ( TYPE .EQ. 'GLOB' ) THEN
C        === TRAMNSMISSION GLOBALE ===
         IBACK = IBACK + 1
         DESREF(4,NBDES) = 0
         DESREF(5,NBDES) = 0
         IF (SAVE) WRITE(NFDATA,400) TYPE, DESREF(1,NBDES),
     +         DESREF(2,NBDES),0,0
         GOTO 1
      ENDIF
C
       INDIC = 1
       ICONT = NBDES
    4 CONTINUE
      IF ( TYPE(1:2) .NE. 'FA' ) THEN
         IF (SAVE) WRITE(IMPRIM,214)
         CALL LIBENT(DESREF(4,NBDES))
      ELSE
         DESREF(4,NBDES) = -1
C                        = I.E. QUELQUE SOIT LE NUMERO
      ENDIF
      IF (SAVE) WRITE(IMPRIM,216)
      CALL LIBENT(DESREF(5,NBDES))
      IF ( TYPE(1:2) .NE. 'FA' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,401) TYPE,
     +      DESREF(1,NBDES),DESREF(2,NBDES),DESREF(4,NBDES),
     +      DESREF(5,NBDES)
      ELSE
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,402) TYPE,DESREF(5,NBDES)
      ENDIF
      IF ( NBRE .GT. 1 ) THEN
         IF ( INDIC .EQ. NBRE ) GO TO 1
         NBDES = NBDES + 1
         DESREF(1,NBDES) = DESREF(1,ICONT)
         DESREF(2,NBDES) = DESREF(2,ICONT)
         DESREF(3,NBDES) = DESREF(3,ICONT)
         ICONT = ICONT + 1
         INDIC = INDIC + 1
         GO TO 4
      END IF
      GO TO 1   
C
C 100 FORMAT(/' ** TRANSFER OF REFERENCES AND SUB-DOMAINS ** '/ )       #GB
C 102 FORMAT(' KEYWORD  ( OR HELP ) ?  ')                               #GB
C 502 FORMAT(' %% ERROR REFCOW : BAD CHOICE')                           #GB
C 106 FORMAT(' >> OK')                                                  #GB
C 210 FORMAT(' ** SECTION INTERVALS TO CONSIDER : ')                    #GB
C 212 FORMAT(' BOTTOM SECTION                    (I) NSINF'/            #GB
C    +       ' TOP SECTION                       (I) NSSUP')            #GB
C 213 FORMAT(' NUMBER OF 2D NUMBERS TO TRANSFER  (I) NBRE2D')           #GB
C 214 FORMAT(' NUMBER TO CONSIDER                (I) NUMOLD')           #GB
C 216 FORMAT(' NUMBER TO ASSIGN                  (I) NUMNEW')           #GB
C 320 FORMAT(' %% ERROR : THE SECTION MUST VARY FROM 0 TO ',I6)         #GB
C 322 FORMAT(' %% ERROR : THE TOP SECTION MUST BE ',                    #GB
C    +       '> OR = TO TEH BOTTOM SECTION.')                           #GB
C 424 FORMAT(1X,A)                                                      #GB
C 326 FORMAT(' ** A GLOBAL DESCRIPTION CAN ONLY EXIST AT THE',          #GB
C    + ' FIRST POSITION',/,                                             #GB
C    + ' IF YOU WANT THIS DESCRIPTION DELETE THE PREVIOUS')             #GB
C 400 FORMAT(1X,A4,4I6,T41,'$ TYPE : FROM .. TO .. , BIDON , BIDON')    #GB
C 401 FORMAT(1X,A4,4I6,T41,'$ TYPE : FROM .. TO .. , .. 2D DATA .. 3D') #GB
C 402 FORMAT(1X,A4,I6,T41,'$ TYPE : NUMBER ASSIGNED ')                  #GB
C                                                                       #GB
C
  100 FORMAT(/' ** TRANSFERTS DES REFERENCES ET SOUS DOMAINES ** '/ )   #F
  102 FORMAT(' MOT CLE  ( OU HELP ) ?  ')                               #F
  502 FORMAT(' %% ERREUR REFCOW : MAUVAIS CHOIX')                       #F
  106 FORMAT(' >> OK')                                                  #F
  210 FORMAT(' ** INTERVALLE DE SECTIONS A CONSIDERER : ')              #F
  212 FORMAT(' SECTION INFERIEURE                (I) NSINF'/            #F
     +       ' SECTION SUPERIEURE                (I) NSSUP')            #F
  213 FORMAT(' NOMBRE DE NUMEROS 2D A TRANSFERER (I) NBRE2D')           #F
  214 FORMAT(' NUMERO A CONSIDERER               (I) NUMOLD')           #F
  216 FORMAT(' NUMERO A AFFECTER                 (I) NUMNEW')           #F
  320 FORMAT(' %% ERREUR : LA SECTION DOIT VARIER DE 0 A ',I6)          #F
  322 FORMAT(' %% ERREUR : LA SECTION SUPERIEURE DOIT ',                #F
     +       'ETRE PLUS > OU = A LA SECTION INFERIEURE.')               #F
  424 FORMAT(1X,A)                                                      #F
  326 FORMAT(' ** UNE DESCRIPTION GLOBALE NE PEUT EXISTER QU''EN ',     #F
     + ' PREMIERE POSITION',/,                                          #F
     + '  SI VOUS SOUHAITEZ CETTE DESCRIPTION ANNULEZ LES PRECEDANTES') #F
  400 FORMAT(1X,A4,4I6,T41,'$ TYPE : DE .. A .. , BIDON , BIDON')       #F
  401 FORMAT(1X,A4,4I6,T41,'$ TYPE : DE .. A .. , .. 2D DONNE .. 3D')   #F
  402 FORMAT(1X,A4,I6,T41,'$ TYPE : NUMERO AFFECTE ')                   #F
                                                                        #F
      END   
