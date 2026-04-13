      SUBROUTINE DEFFOW(M,NBCOU,NFDATA,SAVE,XM,IATABZ,ZINF,BFONC,IBACK,
     +                  MAXFON,NBFONC,NUCOU,MAT)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DEFINIR UNE FONCTION POUR MA23XX
C ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C IN :
C --    M : LE SUPER TABLEAU
C       NFDATA : NUMERO D'UNITE LOGIQUE DU FICHIER DE SAUVEGARDE
C       SAVE = .TRUE. SI IL FAUT SAUVER SUR NFDATA
C OUT :
C ---   NBCOU : NOMBRE DE COUCHES
C       IATABZ: ADRESSE DU TABLEAU MANUEL
C       ZINF  : COTE DE LA SECTION 0 SI ON L'A CHANGE LORS DE 
C               L'ADRESSAGE MANUEL ( M(IATABZ) = ZINF SINON 0 )
C       BFONC : .TRUE. SI LA COTE DE LA BASE INFERIEURE EST DONNEE PAR
C              SOUS-PROGRAMME
C REMARQUE :
C --------
C     NUCOU(3,.) = -1 --> TYPE MATRICE
C                = -2 --> XYZ23
C                = -3 --> XYZ33
C                = -4 --> MTRANS
C                = -5 --> INTERPOL
C                = -6 --> MINTERPOL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.GOLGOLAB  INRIA  1988
C ......................................................................
      PARAMETER ( PI=3.14159 )
      CHARACTER*200 REP,FONC,OUINON*4
      INTEGER M(*),NUCOU(3,MAXFON),DIMTAB
      REAL    MAT(4,4,MAXFON),XM(*)

      LOGICAL COMBIN,SAVE,ITEST,ISORT,BFONC
C

C
      IMPRIM = IINFO('I')
      IEBASE = 0
      BFONC  = .FALSE.
      COMBIN = .FALSE.
      NBFONC = 1
      DIMTAB = 0
      IATABZ = - 1
      NUCOU(1,1) = 0
      JOPT   = 0
C
      IF ( SAVE ) WRITE(IMPRIM,20)
C
   1  IF (SAVE) WRITE(IMPRIM,10)
      CALL LIBMAJ(REP)
      CALL CORREC(REP)
C
      IF ( REP(1:4) .EQ. 'TRAN' ) THEN
C        ===   DEFINITION D'UNE DROITE   ===
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' TRAN'
         IF (.NOT. COMBIN )
     +      CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
C
         IF (SAVE) WRITE(IMPRIM,50)
         IF (SAVE) WRITE(IMPRIM,60)
         CALL LIBRSP(VX)
         CALL LIBRSP(VY)
         CALL LIBRSP(VZ)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,451) VX,VY,VZ
C
         IF ( COMBIN ) THEN
            NBFONC = NBFONC - 1
         ELSE
            CALL MATUNI(MAT(1,1,NBFONC))
         ENDIF
         CALL TRSLL(VX,VY,VZ,MAT(1,1,NBFONC))
C
         COMBIN = . FALSE.
         NBFONC = NBFONC + 1
C
C
      ELSE IF ( REP(1:4) .EQ. 'MTRA' ) THEN
C        ===   TRANSLATION VERTICALE MANUELLE   ===
         IF ( COMBIN ) THEN
            IF (SAVE) WRITE(IMPRIM,200)
            GOTO 1
         ENDIF
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' MTRAN'
         CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
         NUCOU(3,NBFONC) = -4
         IF (SAVE) WRITE(IMPRIM,304)
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:4) .EQ. 'INTE' ) THEN
C        ===   INTERPOLATION AUTOMATIQUE   ===
         IF ( COMBIN ) THEN
            IF (SAVE) WRITE(IMPRIM,200)
            GOTO 1
         ENDIF
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' INTERPOLE '
         CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
         NUCOU(3,NBFONC) = -5
   25    IF ( SAVE ) THEN
            WRITE(IMPRIM,400)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 25
            IF ( ITEST ) THEN
               IFINT = 1
               WRITE (NFDATA,452) IFINT
               IOPT  = 0
               KOPT  = 23
               LFONC = NBFONC
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,IOPT,IBACK)
               NUCOU(3,NBFONC) = 5
            ELSE
               IF (SAVE) WRITE(IMPRIM,40)
               IFINT = 0
               WRITE (NFDATA,453) IFINT
            END IF
         ELSE
            CALL LIBENT(IFINT)
            IF ( IFINT .EQ. 1 ) THEN
               IF ( JOPT .EQ. 0 ) JOPT  = 1
               KOPT  = 23
               LFONC = NBFONC
               NUCOU(3,NBFONC) = 5
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,JOPT,IBACK)
            END IF
         END IF
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:4) .EQ. 'MINT' ) THEN
C        ===   INTERPOLATION MANUELLE   ===
         IF ( COMBIN ) THEN
            IF (SAVE) WRITE(IMPRIM,200)
            GOTO 1
         ENDIF
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' MINTERPOLE '
         CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
         NUCOU(3,NBFONC) = -6
   24    IF ( SAVE ) THEN
            WRITE(IMPRIM,400)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 24
            IF ( ITEST ) THEN
               IFINT = 1
               WRITE (NFDATA,452) IFINT
               IOPT  = 0
               KOPT  = 23
               LFONC = NBFONC
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,IOPT,IBACK)
               NUCOU(3,NBFONC) = 6
            ELSE
               IF (SAVE) WRITE(IMPRIM,40)
               IFINT = 0
               WRITE (NFDATA,453) IFINT
            END IF
         ELSE
            CALL LIBENT(IFINT)
            IF ( IFINT .EQ. 1 ) THEN
               IF ( JOPT .EQ. 0 ) JOPT  = 1
               KOPT  = 23
               LFONC = NBFONC
               NUCOU(3,NBFONC) = 6
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,JOPT,IBACK)
            END IF
         END IF
         IF (SAVE) WRITE(IMPRIM,304)
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:4) .EQ. 'ROTA' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' ROTA'
C        ===   DEFINITION D'UN ARC DE CERCLE   ===
         IF ( .NOT. COMBIN )
     +       CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
C
         IF (SAVE) WRITE(IMPRIM,110)
         IF (SAVE) WRITE(IMPRIM,130)
         CALL LIBRSP(ANGLE)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,454) ANGLE
         ANGLE = ANGLE * PI / 180.
C
         CALL LIBRSP(X)
         CALL LIBRSP(Y)
         CALL LIBRSP(Z)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,455) X,Y,Z
         CALL LIBRSP(VX)
         CALL LIBRSP(VY)
         CALL LIBRSP(VZ)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,456) VX,VY,VZ
C
         IF ( COMBIN ) THEN
            NBFONC = NBFONC - 1
         ELSE
            CALL MATUNI(MAT(1,1,NBFONC))
         ENDIF
         CALL ROTAXX(X,Y,Z,VX,VY,VZ,ANGLE,MAT(1,1,NBFONC))
C
         COMBIN = .FALSE.
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:4) .EQ. 'DILA' ) THEN
C        ===   DEFINITION D'UNE DILATATION ANISOTROPE   ===
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' DILA'
         IF ( .NOT. COMBIN )
     +      CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
C
         IF (SAVE) WRITE(IMPRIM,220)
         IF (SAVE) WRITE(IMPRIM,230)
         CALL LIBRSP(DX)
         CALL LIBRSP(DY)
         CALL LIBRSP(DZ)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,457) DX,DY,DZ
C
         CALL LIBRSP(X)
         CALL LIBRSP(Y)
         CALL LIBRSP(Z)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,458) X,Y,Z
C
         IF ( COMBIN ) THEN
            NBFONC = NBFONC - 1
         ELSE
            CALL MATUNI(MAT(1,1,NBFONC))
         ENDIF
         CALL TRSLL(-X,-Y,-Z,MAT(1,1,NBFONC))
         CALL SCALEE(DX,DY,DZ,MAT(1,1,NBFONC))
         CALL TRSLL(X,Y,Z,MAT(1,1,NBFONC))
C
         COMBIN = .FALSE.
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:3) .EQ. 'BAS' ) THEN
         IEBASE = 1
         IF (SAVE) WRITE(IMPRIM,90)
         CALL LIBRSP(ZINF)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,459) ZINF
         GOTO 1
C
      ELSE IF ( REP(1:4) .EQ. 'TABL' ) THEN
         IF ( DIMTAB .NE. 0 ) THEN
            IF ( SAVE) WRITE(IMPRIM,286) DIMTAB
         ENDIF
         IF (SAVE) WRITE(IMPRIM,280)
         CALL LIBENT(IDIM)
         IF ( IDIM .LE. 0 ) THEN
            WRITE(IMPRIM,282)
            GOTO 1
         ENDIF
         DIMTAB = IDIM + 1
         CALL READRE(2,'TABZ',IATABZ,DIMTAB,M,NRET)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,*) 'TABLEAU ',DIMTAB
         IF ( SAVE ) WRITE(IMPRIM,284) DIMTAB-1
C
      ELSE IF ( REP(1:4) .EQ. 'MANU' ) THEN
C
         IF ( DIMTAB .EQ. 0 ) THEN
            IF ( SAVE ) WRITE(IMPRIM,292)
            GOTO 1
         ENDIF
 500     IF ( SAVE ) WRITE(IMPRIM,294)
         CALL LIBENT(IND1)
         IF ( IND1 .LT. 0 .OR. IND1.GT.DIMTAB-1 ) THEN
            IF ( SAVE ) WRITE (IMPRIM,296) DIMTAB-1
            GOTO 500
         ENDIF
 501     IF ( SAVE ) WRITE(IMPRIM,296)
         CALL LIBENT(IND2)
         IF ( IND2 .LT. 0 .OR. IND2.GT.DIMTAB-1 ) THEN
            IF ( SAVE ) WRITE (IMPRIM,300) DIMTAB-1
            GOTO 501
         ENDIF
          IF ( IND2 .LT. IND1 ) THEN
            IF ( SAVE ) WRITE (IMPRIM,302) IND1
            GOTO 501
         ENDIF
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,*) 'MANU ',IND1,IND2,
     +   '   $ ADRESSAGE MANUEL DU TABLEAU ZINT'
         DO 502 I = IND1,IND2
            IF (SAVE) WRITE(IMPRIM,298) I
            CALL LIBRSP(XM(IATABZ+I))
            IBACK = IBACK + 1
            IF (SAVE) WRITE(NFDATA,*) XM(IATABZ+I)
  502    CONTINUE
         IF ( IND1 .EQ. 0 ) THEN
            ZINF = XM(IATABZ)
            IF (SAVE) WRITE(IMPRIM,306) ZINF
         ENDIF
         IF ( SAVE) WRITE(IMPRIM,210)
C
      ELSE IF ( REP(1:4) .EQ. 'XYZ2' ) THEN
C        === FONCTION UTILISATEUR : ECRITE ET COMPILEE PAR LUI MEME
C        === FONCTION LOCALE : PAR RAPPORT A LE COUCHE INFERIEURE
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' XYZ23 '
         CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
         NUCOU(3,NBFONC) = -2
C                        = CODE ASSIGNE DANS CE CAS
         IF ( NUCOU(1,NBFONC) .EQ. 0 ) THEN
            BFONC = .TRUE.
            IEBASE = 1
         END IF
   23    IF ( SAVE ) THEN
            WRITE(IMPRIM,400)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 23
            IF ( ITEST ) THEN
               IFINT = 1
               WRITE (NFDATA,460) IFINT
               IOPT  = 0
               KOPT  = 23
               LFONC = NBFONC
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,IOPT,IBACK)
               NUCOU(3,NBFONC) = 2
            ELSE
               IF (SAVE) WRITE(IMPRIM,30)
               IFINT = 0
               WRITE (NFDATA,453) IFINT
            END IF
         ELSE
            CALL LIBENT(IFINT)
            IF ( IFINT .EQ. 1 ) THEN
               IF ( JOPT .EQ. 0 ) JOPT  = 1
               KOPT  = 23
               LFONC = NBFONC
               NUCOU(3,NBFONC) = 2
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,JOPT,IBACK)
            END IF
         END IF
C
         NBFONC = NBFONC + 1
C
      ELSE IF ( REP(1:4) .EQ. 'XYZ3' ) THEN
C        === FONCTION UTILISATEUR : ECRITE ET COMPILEE PAR LUI MEME
C        === FONCTION GLOBALE : PAR RAPPORT A LA COUCHE DE BASE
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' XYZ33 '
         IF (SAVE) WRITE(IMPRIM,40)
         CALL DEFF2W(NUCOU(1,NBFONC),NFDATA,SAVE,IBACK)
         NUCOU(3,NBFONC) = -3
C                        = CODE ASSIGNE DANS CE CAS
   33    IF ( SAVE ) THEN
            WRITE(IMPRIM,450)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 33
            IF ( ITEST ) THEN
               IFINT = 1
               WRITE (NFDATA,452) IFINT
               IOPT  = 0
               KOPT  = 33
               LFONC = NBFONC
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,IOPT,IBACK)
               NUCOU(3,NBFONC) = 3
            ELSE
               IFINT = 0
               WRITE (NFDATA,453) IFINT
            END IF
         ELSE
            CALL LIBENT(IFINT)
            IF ( IFINT .EQ. 1 ) THEN
               IF ( JOPT .EQ. 0 ) JOPT = 1
               KOPT  = 33
               LFONC = NBFONC
               NUCOU(3,NBFONC) = 3
               CALL MA2DIN(M,NFDATA,KOPT,LFONC,JOPT,IBACK)
            END IF
         END IF
         NBFONC = NBFONC + 1
C
C
      ELSE IF ( REP(1:3) .EQ. 'FIN' .OR. REP(1:1) .EQ. 'F' 
     +      .OR. REP(1:3) .EQ. 'END') THEN
         IF ( NBFONC .EQ. 1 ) THEN
            IF ( SAVE ) THEN
               CALL BIP(1)
               WRITE(IMPRIM,308)
               GOTO 1
            ENDIF
         ENDIF
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' FIN'
         NBFONC = NBFONC - 1
         NBCOU = NUCOU(1,NBFONC + 1) 
         IF ( NUCOU(3,1) .EQ. -3 ) THEN
C           === BASE DONNE PAR LA FONCTION XYZ23 ===
            BFONC = .TRUE.
            IF ( SAVE ) WRITE(IMPRIM,310)
         ENDIF
         RETURN
C
      ELSE IF ( REP(1:12) .EQ. 'ANNULE_TOUT ' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' ANNULE_TOUT '
         NBFONC = 1
         IF (SAVE) WRITE(IMPRIM,180)
         GOTO 1
C
      ELSE IF ( REP(1:7) .EQ. 'ANNULE ' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' ANNULE '
         NBFONC = MAX(1,NBFONC-1)
         IF ( NBFONC .EQ. 1 ) BFONC = .FALSE.
         IF (SAVE) WRITE(IMPRIM,170)
C
      ELSE IF (REP(1:4) .EQ. 'COMB') THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' COMBINE '
         IF ( NBFONC .GT. 0 ) THEN
            COMBIN = .TRUE.
            IF ( SAVE ) WRITE(IMPRIM,190)
         ELSE
            IF (SAVE) WRITE(IMPRIM,200)
         ENDIF
C
      ELSE IF ( REP(1:15) .EQ. 'ANNULE_COMBINE ' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,270) ' ANNULE_COMBINE '
         COMBIN = .FALSE.
         IF (SAVE) WRITE(IMPRIM,210)
      ELSE IF ( REP(1:4) .EQ. 'HELP' ) THEN
         L = LENSTR(REP)
         IF ( L .EQ. 4 ) THEN
            IF ( IEBASE .EQ. 0 ) THEN
               CALL HELP('H','MA23XX','BINF',*1)
            ELSE
               CALL HELP('H','MA23XX','FONCTION',*1)
            END IF
         ELSE IF ( L .GE. 6 ) THEN
            CALL HELP('H','MA23XX',REP(6:L),*1)
         ELSE
            GOTO 1
         ENDIF
      ELSE
         WRITE (IMPRIM,510)
      ENDIF
      GOTO 1
C  
C  10 FORMAT(' KEYWORD ( OR HELP ) ? ')                                 #GB
C 510 FORMAT(' %% ERROR DEFFOW : BAD CHOICE ' )                         #GB
C  20 FORMAT(/' ** DEFINITION OF A FUNCTION **'/)                       #GB
C  30 FORMAT(' >> DO NOT FORGET TO WRITE, COMPILE AND LINK ',           #GB
C    +       /,'FUNCTION : ''XYZ33'' WITH THIS MODULE')                 #GB
C  40 FORMAT(' >> DO NOT FORGET TO WRITE, COMPILE AND LINK ',           #GB
C    +       /,' FUNCTION : ''XYZ23'' WITH THIS MODULE')                #GB
C  50 FORMAT(' FIRST TRANSLATION COMPONENT            (R) VX'/          #GB
C    +       ' SECOND COMPONENT                       (R) VY'/          #GB
C    +       ' THIRD COMPONENT                        (R) VZ')          #GB
C  60 FORMAT(' --  VX. VY. VZ. ?')                                      #GB
C  90 FORMAT(' SIDE OF THE INFERIOR BASIS                 (R) ZINF')    #GB
C 110 FORMAT(' ROTATIONAL ANGLE IN DEGREES                (R)  TETA '/  #GB
C    +       ' ABSCISSA OF A POINT ON THE ROTATIONAL AXIS (R)  X'/      #GB
C    +       ' SITS ORDINATE                              (R)  Y'/      #GB
C    +       ' ITS SIDE                                   (R)  Z'/      #GB
C    +       ' X COMPONENT OF THE ROTATIONAL AXIS         (R)  VX'/     #GB
C    +       ' Y COMPONENT                                (R)  VY'/     #GB
C    +       ' Z COMPONENT                                (R)  VZ')     #GB
C 130 FORMAT(' --  TETA. X. Y. Z. VX. VY. VZ. ?')                       #GB
C 160 FORMAT(' %%  SYNTAX ERROR!')                                      #GB
C 170 FORMAT(' >> LAST FUNCTION DELETED')                               #GB
C 180 FORMAT(' >> DELETE ALL !')                                        #GB
C 190 FORMAT(' >> WAIT FOR THE COMBINATION WITH THE NEXT FUNCTION')     #GB
C 200 FORMAT(' >> NO COMBINATION POSSIBLE')                             #GB
C 210 FORMAT(' >> OK')                                                  #GB
C 220 FORMAT(' DILATION COEFFICIENT IN         X      (R)  DILX'/       #GB
C    +       '                              IN Y      (R)  DILY'/       #GB
C    +       '                              IN Z      (R)  DILZ'/       #GB
C    +       ' ABSCISSA OF AN INVARIENT POINT         (R)  XINV'/       #GB
C    +       ' ITS ORDINATE                           (R)  YINV'/       #GB
C    +       ' ITS SIDE                               (R)  ZINV')       #GB
C 230 FORMAT(' --  DILX DILY DILZ XINV YINV ZINV ?')                    #GB
C 270 FORMAT(A)                                                         #GB
C 280 FORMAT(' NUMBER OF LAYERS IN THE ENTIRE DOMAIN  (I) NBCOU')       #GB
C 282 FORMAT(' >> NO EFFECT. RETURN.')                                  #GB
C 284 FORMAT(' >> ADDRESSED ARRAY; INDEX VARIES BETWEEN 0 AND ',I6)     #GB
C 286 FORMAT(' ** AN ARRAY OF DIMENSION ',I6,' HAS ALREADY',            #GB
C    +       ' BEEN ADDRESSED '/,                                       #GB
C    +    ' IF YOU READDRESS AN ARRAY THE PREVIOUS WILL BE DELETED'/,   #GB
C    +       ' IF YOU CHANGE YOUR MIND : TYPE 0')                       #GB
C 290 FORMAT(' >> MANUAL COMPLETION OF ARRAY ZINT.')                    #GB
C 292 FORMAT(' >> NO ARRAY ADRESSE. PROCESS KEYWORD ''TABL''')          #GB
C 294 FORMAT(' INDEX INFERIOR    (I) INDIC1 ')                          #GB
C 296 FORMAT(' INDEX SUPERIOR    (I) INDIC2 ')                          #GB
C 298 FORMAT(' ZINT(',I6,') = ')                                        #GB
C 300 FORMAT(' %% ERROR : THE INDICES VARIES BETWEEN 0 AND ', I6)       #GB
C 302 FORMAT(' %% ERROR : THE 2ND INDEX MUST BE >= ', I6)               #GB
C 304 FORMAT(' ** DO NOT FORGET TO ENTER THE SECTIONS MANUALLY.'/       #GB
C    +       '   PROCESS KEYWORD ''MANU'' FOR THIS ')                   #GB
C 306 FORMAT(' ** THE SIDE OF THE INFERIOR BASIS IS SET TO ',F15.5)     #GB
C 308 FORMAT(' %% YOU HAVE NOT DEFINED THE PROGRESSION FUNCTION')       #GB
C 310 FORMAT(' ** SIDE IN Z OF THE INFERIOR BASIS GIVEN BY XYZ23')      #GB
C 400 FORMAT(' WE INPUT XYZ23 BY A FUNCTION PARSER (YES-NO) ? ')        #GB
C 450 FORMAT(' WE INPUT XYZ33 BY A FUNCTION PARSER (YES-NO) ? ')        #GB
C 451 FORMAT(3E15.7,T51,'$ TRANSLATION VECTOR')                         #GB
C 452 FORMAT(I6,T41,'$ VIA FUNCTION PARSER')                            #GB
C 453 FORMAT(I6,T41,'$ VIA SUBROUTINE')                                 #GB
C 454 FORMAT(E15.7,T51,'$ ANGLE OF ROTATION')                           #GB
C 455 FORMAT(3E15.7,T51,'$ A POINT ON THE AXIS')                        #GB
C 456 FORMAT(3E15.7,T51,'$ ROTATIONAL AXIS')                            #GB
C 457 FORMAT(3E15.7,T51,'$ DILATATION COEF.')                           #GB
C 458 FORMAT(3E15.7,T51,'$ THE FIXED POINT')                            #GB
C 459 FORMAT(1X,'BASE ',4X,E15.7,T51,'$ THE BASIS')                     #GB
C 460 FORMAT(I6,T51,'$ VIA FUNCTION PARSER')                            #GB
C
   10 FORMAT(' MOT CLE ( OU HELP ) ? ')                                 #F
  510 FORMAT(' %% ERREUR DEFFOW : MAUVAIS CHOIX ' )                     #F
   20 FORMAT(/' ** DEFINITION D''UNE FONCTION **'/)                     #F
   30 FORMAT(' >> N''OUBLIEZ PAS D''ECRIRE, DE COMPILER, ET ''LIER'' ', #F
     +       /,'    LA FONCTION : ''XYZ33'' AVEC CE MODULE')            #F
   40 FORMAT(' >> N''OUBLIEZ PAS D''ECRIRE, DE COMPILER, ET ''LIER'' ', #F
     +       /,'    LA FONCTION : ''XYZ23'' AVEC CE MODULE')            #F
   50 FORMAT(' PREMIERE COMPOSANTE DE LA TRANSLATION  (R) VX'/          #F
     +       ' DEUXIEME COMPOSANTE                    (R) VY'/          #F
     +       ' TROISIEME COMPOSANTE                   (R) VZ')          #F
   60 FORMAT(' --  VX. VY. VZ. ?')                                      #F
   90 FORMAT(' COTE DE LA BASE INFERIEURE             (R) ZINF')        #F
  110 FORMAT(' ANGLE DE ROTATION EN DEGRES              (R)  TETA '/    #F
     +       ' ABSCISSE D''UN POINT DE L''AXE DE ROTATION (R)  X'/      #F
     +       ' SON ORDONNEE                             (R)  Y'/        #F
     +       ' SA COTE                                  (R)  Z'/        #F
     +       ' COMPOSANTE EN X DE L''AXE DE ROTATION     (R)  VX'/      #F
     +       ' COMPOSANTE EN Y                          (R)  VY'/       #F
     +       ' COMPOSANTE EN Z                          (R)  VZ')       #F
  130 FORMAT(' --  TETA. X. Y. Z. VX. VY. VZ. ?')                       #F
  160 FORMAT(' %%  ERREUR DE SYNTAXE!')                                 #F
  170 FORMAT(' >> DERNIERE FONCTION ANNULEE')                           #F
  180 FORMAT(' >> ANNULATION DE TOUT !')                                #F
  190 FORMAT(' >> ATTEND LA COMBINAISON AVEC LA PROCHAINE FONCTION')    #F
  200 FORMAT(' >> PAS DE COMBINAISON POSSIBLE')                         #F
  210 FORMAT(' >> OK')                                                  #F
  220 FORMAT(' COEFFICIENT DE DILATATION SELON X      (R)  DILX'/       #F
     +       '                           SELON Y      (R)  DILY'/       #F
     +       '                           SELON Z      (R)  DILZ'/       #F
     +       ' ABSCISSE D''UN POINT INVARIANT          (R)  XINV'/      #F
     +       ' SON ORDONNEE                           (R)  YINV'/       #F
     +       ' SA COTE                                (R)  ZINV')       #F
  230 FORMAT(' --  DILX DILY DILZ XINV YINV ZINV ?')                    #F
  270 FORMAT(A)                                                         #F
  280 FORMAT(' NOMBRE DE COUCHES POUR TOUT LE DOMAINE (I) NBCOU')       #F
  282 FORMAT(' >> NON AFFECTE. RETOUR.')                                #F
  284 FORMAT(' >> TABLEAU ADRESSE; INDICE VARIANT ENTRE 0 ET ',I6)      #F
  286 FORMAT(' ** UN TABLEAU DE DIMENSION ',I6,' A DEJA ETE ADRESSE '/  #F
     +       ' SI VOUS READRESSEZ UN TABLEAU LE PRECEDANT SERA DETRUIT'/#F
     +       ' SI VOUS REGRETTEZ : TAPEZ 0')                            #F
  290 FORMAT(' >> REMPLISSAGE MANUEL DU TABLEAU ZINT.')                 #F
  292 FORMAT(' >> PAS DE TABLEAU ADRESSE. FAIRE LE MOT-CLE ''TABL''')   #F
  294 FORMAT(' INDICE INFERIEUR    (I) INDIC1 ')                        #F
  296 FORMAT(' INDICE SUPERIEUR    (I) INDIC2 ')                        #F
  298 FORMAT(' ZINT(',I6,') = ')                                        #F
  300 FORMAT(' %% ERREUR : LES INDICES VARIENT ENTRE 0 ET ', I6)        #F
  302 FORMAT(' %% ERREUR : LE 2IEME INDICE DOIT ETRE >= ', I6)          #F
  304 FORMAT(' ** N''OUBLIEZ PAS DE DONNER MANUELLEMENT LES SECTIONS.'/ #F
     +       '    FAIRE LE MOT-CLE ''MANU'' POUR CELA ')                #F
  306 FORMAT(' ** LA COTE DE LA BASE INFERIEURE VAUDRA ',F15.5)         #F
  308 FORMAT(' %% VOUS N''AVEZ PAS DEFINI DE FONCTION DE MONTEE')       #F
  310 FORMAT(' ** COTE EN Z DE LA BASE INFERIEURE DONNEE PAR XYZ23')    #F
  400 FORMAT(' ON DONNE XYZ23 PAR FONCTION INTERPRETEE (OUI-NON) ? ')   #F
  450 FORMAT(' ON DONNE XYZ33 PAR FONCTION INTERPRETEE (OUI-NON) ? ')   #F
  451 FORMAT(3E15.7,T51,'$ VECTEUR TRANSLATION')                        #F
  452 FORMAT(I6,T41,'$ VIA F. INTERPRETEE')                             #F
  453 FORMAT(I6,T41,'$ VIA SUBROUTINE')                                 #F
  454 FORMAT(E15.7,T51,'$ ANGLE DE ROTATION')                           #F
  455 FORMAT(3E15.7,T51,'$ UN POINT DE L''AXE')                         #F
  456 FORMAT(3E15.7,T51,'$ AXE DE ROTATION')                            #F
  457 FORMAT(3E15.7,T51,'$ COEF DE DILATATION')                         #F
  458 FORMAT(3E15.7,T51,'$ LE POINT FIXE')                              #F
  459 FORMAT(1X,'BASE ',4X,E15.7,T51,'$ LA BASE')                       #F
  460 FORMAT(I6,T51,'$ VIA F. INTERPRETEE')                             #F
C 
      END
