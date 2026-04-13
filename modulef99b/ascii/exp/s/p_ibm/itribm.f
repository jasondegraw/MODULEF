      SUBROUTINE ITRIBM(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
      REAL T1( *),T2( *),T3( *)
      INTEGER IT1( *),IT2( *),IT3( *)
      CHARACTER*(*) STRING
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : DEFINIR LE PERIFERIQUE IBM - GDDM
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
cx      COMMON/KEYBOA/BS,CR
cx     +     , DEL,MARK,LINE_DEL,CHAR_DEL,MARG_LEFT,CMD,SHELL,MARG_RIGHT
cx     +           ,PAD_LEFT,CURS_DOWN,PAD_RIGHT,CURS_LEFT,NEXT_WINDOW
cx     +           ,CURS_RIGHT,PAD_UP,CURS_UP,PAD_DOWN
cx     +           ,POP,AGAIN,EXIT,BACK_SPACE,RETURN
cx     +           ,COPY,TPAST,GROW,MOVE,HOLD,CUT,UNDO,HELP
cx     +           ,FUNCT1,FUNCT2,FUNCT3,FUNCT4,FUNCT5
cx     +           ,FUNCT6,FUNCT7,FUNCT8,FUNCT9
cx      CHARACTER*1 BS,CR
cx      CHARACTER*1 DEL,MARK,LINE_DEL,CHAR_DEL,MARG_LEFT,CMD,SHELL
cx     +                                ,MARG_RIGHT
cx     +           ,PAD_LEFT,CURS_DOWN,PAD_RIGHT,CURS_LEFT,NEXT_WINDOW
cx     +           ,CURS_RIGHT,PAD_UP,CURS_UP,PAD_DOWN
cx      CHARACTER*1 POP,AGAIN,EXIT,BACK_SPACE,RETURN
cx      CHARACTER*1 COPY,TPAST,GROW,MOVE,HOLD,CUT,UNDO,HELP
cx      CHARACTER*1 FUNCT1,FUNCT2,FUNCT3,FUNCT4,FUNCT5
cx     +           ,FUNCT6,FUNCT7,FUNCT8,FUNCT9
C
 
      include 'key_board.ins'
 
 
C ...
      INTEGER SAMPLES
      PARAMETER (SAMPLES=1024 )
      INTEGER   KEYNUM, FLAGS(SAMPLES)
      CHARACTER KEYCAR*4,KEY*1,CHAR*1,COUT*5,BUF*500
      CHARACTER*1 MOUSEV(2)
      CHARACTER*16 TERM_ID
      EQUIVALENCE(KEYNUM,KEYCAR), (FLAGS,BUF)
C ...
      INTEGER ENABLE/1/,DISABLE/0/
      INTEGER CHOICE/1/,LOCATOR/2/,PICK/3/,LITERAL/4/,STROKE/5/
      INTEGER MOUSE/10/, ALFAKEY/8/,PFKEY/1/,ENTER/0/,MORE/1/
      INTEGER TOTPOINTS,LTYPE,COLOR,IOUT,QUEUE,SHOW
      REAL ZERO,EPAIS,ROUT,CMIN,CMAX
      REAL V1(4),V2(2)
***   REAL XX(SAMPLES),YY(SAMPLES)
      INTEGER IZERO
      SAVE TERM_ID
      DATA ZERO/0./,IZERO/0/
      SAVE  X,  Y, X0, Y0
      DATA  X,  Y, X0, Y0
     .    /5., 5., 5., 5./
C
C     TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C     EN CENTIMETRES
 
C
 1000 CONTINUE
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
      IF(INSTRU.LT.0)THEN
C                            INTERROGATION DU DEVICE.
        IF(    INSTRU.EQ.-1)THEN
C                            IMPRESSION.
          CALL WCHARI(IT1(1),' ... TERMINAL IBM - GDDM')
          CALL FSQURY(2,1,21,FLAGS)
          IS_CHOICE = FLAGS(11)
          IF(IS_CHOICE.EQ.-1) THEN
            CALL WCHARI(IT1(1),
     .        'ITRIBM> NO CHOICE DEVICE AVAILABLE FOR THIS TERMINAL')
            ENDIF
          IS_DEVICE = FLAGS(12)
          IF(IS_DEVICE.EQ.-1) THEN
            CALL WCHARI(IT1(1),
     .        'ITRIBM> NO LOCATOR DEVICE AVAILABLE FOR THIS TERMINAL')
            ENDIF
          CALL FSQURY(2,1,21,FLAGS)
          IS_DEVICE = FLAGS(15)
          IF(IS_DEVICE.EQ.-1) THEN
            CALL WCHARI(IT1(1),
     .        'ITRIBM> NO STROKE DEVICE AVAILABLE FOR THIS TERMINAL')
            ENDIF
          CALL FSQURY(2,1,21,FLAGS)
          IS_DEVICE = FLAGS(14)
          IF(IS_DEVICE.EQ.-1) THEN
            CALL WCHARI(IT1(1),
     .         'ITRIBM> NO STRING DEVICE AVAILABLE FOR THIS TERMINAL')
            ENDIF
          RETURN
        ELSEIF(INSTRU.EQ.-2 .OR. INSTRU.EQ.-3)THEN
C                            DEFINITION DES PARAMETRE D'APPEL SANS
C                            DIALOG.
          MOUSEV(1)='$'
          MOUSEV(2)='|'
          IT2(1)=1
          IT2(2)=ICHAR(MOUSEV(1))
          IT2(3)=ICHAR(MOUSEV(2))
          RETURN
        ENDIF
      ENDIF
      CALL WCHARI(INSTRU,'ITRIBM>  CODOP INCONNU.')
      RETURN
*
    1 CONTINUE
* --- initialisation du terminal ------------------------ (s.p. DEVICI)
C       IN:
C     IT1= NUMERO DU PERIPHERIQUE
C     IT2(1)= TYPE DU CURSEUR
C     IT2(2)= VALEUR EN ENTIER DU CARACTERE QUI DOIT ETRE RENDU PAR LE
C             BOUTON 1
C     IT2(3)= VALEUR EN ENTIER DU CARACTERE QUI DOIT ETRE RENDU PAR LE
C             BOUTON 2
C     IT2(4)= VALEUR EN ENTIER DU CARACTERE QUI DOIT ETRE RENDU PAR LE
C             BOUTON 3
*       PRINT*,'INITIALISATION DE ITRCTXE'
* ---------------------------------------------------------------------
      CALL PERIBM(1,ZERO,ZERO,ZERO,IZERO,IZERO,IZERO,IZERO,' ')
*
*     Recognize the terminal ...
      CALL FSQURY(2,1,21,FLAGS)
*                                             5279 InfoWindow ...
      IF      ( FLAGS(3).EQ.720  .AND. FLAGS(4).EQ.512  ) THEN
         TERM_ID='5279 INFO'
*                                             3192 G ...
      ELSE IF ( FLAGS(3).EQ.720  .AND. FLAGS(4).EQ.384  ) THEN
         TERM_ID='3192 G'
*                                             8514 PS/2 ...
      ELSE IF ( FLAGS(3).EQ.1032 .AND. FLAGS(4).EQ.740  ) THEN
         TERM_ID='8514 PS/2'
*                                             3270 PC/GX ...
      ELSE IF ( FLAGS(3).EQ.960  .AND. FLAGS(4).EQ.1000 ) THEN
         TERM_ID='8514 PC/GX'
      ENDIF
*
*     Set table dimensions as screen dimensions otherwise you
*     must change in order to have the dimensions of your table
*
      CALL PERIBM(17,V1,V2,ZERO,IZERO,IZERO,IZERO,IZERO,' ')
      XMIN = V1(1)
      XMAX = V1(2)
      YMIN = V1(3)
      YMAX = V1(4)
C     SELECTIONNER LE CURSEUR EN FONCTION DE IT2(1)
C            .....
C                            CARACTERES RENDUS PAR LA SOURIS.
      MOUSEV(1)='$'
      MOUSEV(2)='|'
C                            VALEURS DES TOUCHES POUR IBM-GDDM.
C                            CARACTER BACKSPACE}
      BS=CHAR(1)
C                            CARACTER RETURN
      CR=CHAR(19)
C                            caracter del
      DEL=CHAR(0)
C                            marquage
      MARK=CHAR(0)
C                            touche del line
      LINE_DEL=CHAR(0)
C                            TOUCHE DEL CHAR
      CHAR_DEL=CHAR(8)
C                            touche a gauche du texte
      MARG_LEFT=CHAR(0)
C                            touche commande
      CMD=CHAR(0)
C                            touche a droite du texte
      MARG_RIGHT=CHAR(0)
C                            touche a gauche de l'ecran
      PAD_LEFT=CHAR(0)
C                            TOUCHE CURSEUR VERS LE BAS
      CURS_DOWN=CHAR(5)
C                            touche a droite de l'ecran
      PAD_RIGHT=CHAR(0)
C                            touche curseur vers la gauche
      CURS_LEFT=CHAR(6)
C                            touche fenetre suivante
      NEXT_WINDOW=CHAR(0)
C                            touche curseur vers la droite
      CURS_RIGHT=CHAR(7)
C                            touche en haut de l'ecran
      PAD_UP=CHAR(0)
C                            touche curseur vers le haut
      CURS_UP=CHAR(4)
C                            touche le bas de l'ecran
      PAD_DOWN=CHAR(0)
C                            touche pop fenetre
      POP=CHAR(0)
C                            touche  again
      AGAIN=CHAR(0)
C                            touche exit de la fenetre
      EXIT=CHAR(0)
C                            touche touche back space
      BACK_SPACE=CHAR(1)
C                            touche return
      RETURN=CHAR(64)
C                            touches de fonctions
      FUNCT1=CHAR(0)
      FUNCT2=CHAR(0)
      FUNCT3=CHAR(0)
      FUNCT4=CHAR(0)
      FUNCT5=CHAR(0)
      FUNCT6=CHAR(0)
      FUNCT7=CHAR(0)
      FUNCT8=CHAR(0)
      FUNCT9=CHAR(0)
C                            touche creer un shell
      SHELL=CHAR(0)
C                            touche copy
      COPY=CHAR(0)
C                            touche  past buffer
      TPAST=CHAR(0)
C                            touche  grow de la fenetre
      GROW=CHAR(0)
C                            touche  hold fenetre
      HOLD=CHAR(0)
C                            touche cut texte
      CUT=CHAR(0)
C                            touche undo
      UNDO=CHAR(0)
C                            touche move fenetre
      MOVE=CHAR(0)
C                            touche help
      HELP=CHAR(0)
C                            si ecran occulter par une fenetre
      redraw=char(254)                                        
c                            si modification de la taille de l'ecran
      resize=char(255)
      RETURN
 
    2 CONTINUE
* --- entree d'une position ------------------------------ (s.p. GETXY)
C        RENVOIE  T1(1)=X,T2(1)=Y
* ---------------------------------------------------------------------
      CALL FSQURY(2,1,21,FLAGS)
      IS_DEVICE = FLAGS(12)
      IF(IS_DEVICE.EQ.-1) THEN
C       CALL WCHARI(IT1(1),
C    .    'ITRIBM> NO LOCATOR DEVICE AVAILABLE FOR THIS TERMINAL')
        PAUSE 'ITRIBM> NO LOCATOR DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
*     X   = 5.0
*     Y   = 5.0
      CALL GDDMSG(2,' ',IOUT,ROUT,COUT)
      CALL GDDMSG(5,' LOCATOR VALUE ? ',IOUT,ROUT,COUT)
      CALL GSILOC(1,0,X,Y)
      CALL GSENAB(LOCATOR,1,ENABLE)
20    CALL FSALRM
21    CALL GSREAD(1,IDEV,IDEVID)
      IF(IDEV.NE.LOCATOR) GO TO 21
         CALL GSQLOC(INWIN,X,Y)
         IF(INWIN.EQ.0) GO TO 20
      CALL GSENAB(LOCATOR,1,DISABLE)
      T1(1) = X
      T2(1) = Y
      CALL GDDMSG(10,' ',IOUT,ROUT,COUT)
      RETURN
 
    3 CONTINUE
* --- entree d'une position et saisie d'un caractere ---- (s.p. GETXYC)
C        RENVOIE  T1(1)=X,T2(1)=Y, STRING(1:1)=KEY
* ---------------------------------------------------------------------
      CALL FSQURY(2,1,21,FLAGS)
      IS_CHOICE = FLAGS(11)
      IF(IS_CHOICE.EQ.-1) THEN
        PAUSE 'ITRIBM> NO CHOICE DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
      IS_DEVICE = FLAGS(12)
      IF(IS_DEVICE.EQ.-1) THEN
        PAUSE 'ITRIBM> NO LOCATOR DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
*     X   = 5.0
*     Y   = 5.0
      KEY = ' '
      KEYCAR = KEY
      CALL GDDMSG(2,' ',IOUT,ROUT,COUT)
      CALL GDDMSG(5,' LOCATOR/CHOICE VALUE ? ',IOUT,ROUT,COUT)
      CALL GSILOC(1,0,X,Y)
      CALL GSENAB(LOCATOR,1,ENABLE)
      IF(IS_CHOICE.LT.8) THEN
         CALL GSENAB(CHOICE,ENTER,ENABLE)
         CALL GSENAB(CHOICE,PFKEY,ENABLE)
      ELSE
         IF (TERM_ID(1:9).EQ.'5279 INFO') THEN
            CALL GSENAB(CHOICE,MOUSE,ENABLE)
            CALL GSENAB(CHOICE,PFKEY,ENABLE)
         ELSE
            CALL GSENAB(CHOICE,MOUSE,ENABLE)
            CALL GSENAB(CHOICE,ALFAKEY,ENABLE)
            ENDIF
         ENDIF
30    CALL FSALRM
31    CALL GSREAD(1,IDEV,IDEVID)
      IF(IDEV.EQ.CHOICE) THEN
         KEY_TYPE = IDEVID
         CALL GSQCHO(KEYNUM)
         IF(KEY_TYPE.EQ.MOUSE) THEN
           IF(KEYNUM.EQ.1) THEN
             KEY = '$'
           ELSE IF(KEYNUM.EQ.2) THEN
             KEY = '|'
           ELSE
             KEY = '?'
             ENDIF
         ELSE IF(KEY_TYPE.EQ.ENTER.OR.KEY_TYPE.EQ.PFKEY) THEN
           KEY = CHAR(240+MOD(KEYNUM,10))
         ELSE
           KEY = KEYCAR(4:4)
           ENDIF
         ENDIF
      IF(IDEV.NE.LOCATOR) GO TO 31
         CALL GSQLOC(INWIN,X,Y)
         IF(INWIN.EQ.0) GO TO 30
      CALL GSENAB(LOCATOR,1,DISABLE)
      IF(IS_CHOICE.LT.8) THEN
         CALL GSENAB(CHOICE,ENTER,DISABLE)
         CALL GSENAB(CHOICE,PFKEY,DISABLE)
      ELSE
         IF (TERM_ID(1:9).EQ.'5279 INFO') THEN
            CALL GSENAB(CHOICE,MOUSE,DISABLE)
            CALL GSENAB(CHOICE,PFKEY,DISABLE)
         ELSE
            CALL GSENAB(CHOICE,MOUSE,DISABLE)
            CALL GSENAB(CHOICE,ALFAKEY,DISABLE)
            ENDIF
         ENDIF
      T1(1) = X
      T2(1) = Y
      STRING(1:1) = KEY
      CALL GDDMSG(10,' ',IOUT,ROUT,COUT)
 
      IF (KEY.EQ.'%') THEN
         CALL GSCLR
         CALL GSSEG(1)
         GOTO 1000
      ENDIF
 
      RETURN
 
 
    4 CONTINUE
* --- entree d'une ligne brisee ------------------------- (s.p. STROKE)
C     EDITION D'UNE LIGNE BRISEE
C        EN ENTREE :
C           IT1(1)= NOMBRE MAXIMUM DE POINTS A RENTRER
C        EN SORTIE :
C           IT2(1)= NOMBRE DE POINTS EFFECTIVEMENT RENTRES
C            T1 = TABLEAU DES X
C            T2 = TABLEAU DES Y
C
C       UTILISATION DE STROKE
C     POUR ENTRER DES POINTS: MOUSE BUTTON(START/STOP) CONTINOUS
C                             OR POLYMARKER MODE
C     POUR ENTRER LE DERNIER POINT QUE VOUS DESIREZ ENTRER:TAPER E
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ D
C     POUR ENTRER UN POINT ET SAVOIR COMBIEN SONT ENTRE:TAPEZ Q
C     POUR VOIR LES TRAITS: TAPEZ  S
C     POUR CHANGER LE STROKE MODE: TAPEZ  K
C     POUR AVOIR PLUS HELP: TAPEZ  N
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,
C              ILS SONT JOINT.
* ---------------------------------------------------------------------
      CALL FSQURY(2,1,21,FLAGS)
      IS_DEVICE = FLAGS(15)
      IF(IS_DEVICE.EQ.-1) THEN
        PAUSE 'ITRIBM> NO STROKE DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
*     X0      = 5.0
*     Y0      = 5.0
      MPOINTS = MAXP
      TOTPOINTS = 0
 40   CONTINUE
 
      CALL GDDMSG(2,' ',IOUT,ROUT,COUT)
*
      IF(KSTROKE.EQ.1) THEN
*        Continous stroke mode
         CALL GSISTK(1,1,2,X0,Y0,MAXP)
*        help message
         CALL GDDMSG(3,' ',IOUT,ROUT,COUT)
      ELSE
*        Polylocator stroke mode
         CALL GSISTK(1,2,1,X0,Y0,MAXP)
*        help message
         CALL GDDMSG(4,' ',IOUT,ROUT,COUT)
         ENDIF
*
      CALL GSENAB(CHOICE,ALFAKEY,ENABLE)
      CALL GSENAB(STROKE ,1,ENABLE)
      CALL FSALRM
      KIO = 1
 45   CALL GSREAD(KIO,IDEV,IDEVID)
      KIO = 0
      IF(IDEV.EQ.CHOICE) THEN
         KEY = ' '
         KEYCAR = KEY
         KEY_TYPE = IDEVID
         CALL GSQCHO(KEYNUM)
         KEY = KEYCAR(4:4)
      ELSEIF(IDEV.EQ.STROKE.AND.MPOINTS.GT.0) THEN
         IF(MPOINTS.GT.SAMPLES) MPOINTS = SAMPLES
         IPOINT = TOTPOINTS + 1
         CALL GSQSTK(MPOINTS,FLAGS,T1(IPOINT),T2(IPOINT),NPOINTS)
         TOTPOINTS = TOTPOINTS + NPOINTS
         MPOINTS   = MAXP - TOTPOINTS
         ENDIF
 
      CALL GSQSIM(QUEUE)
      IF(QUEUE.EQ.MORE) GO TO 45
*
      IF(TOTPOINTS.GT.MAXP)  TOTPOINTS = MAXP
*
      CALL GDDMSG(11,' ',IOUT,ROUT,COUT)
      IF(KEY.EQ.' ') THEN
         CONTINUE
      ELSEIF(KEY.EQ.'D'.OR.KEY.EQ.'d') THEN
         TOTPOINTS = TOTPOINTS - 1
         MPOINTS   = MPOINTS + 1
         CALL GDDMSG(5,'   ONE POINT DISCARDED.',IOUT,ROUT,COUT)
      ELSEIF(KEY.EQ.'R'.OR.KEY.EQ.'r') THEN
         TOTPOINTS = 0
         MPOINTS   = MAXP
         CALL GDDMSG(5,'   ALL POINTS DISCARDED.',IOUT,ROUT,COUT)
      ELSEIF(KEY.EQ.'E'.OR.KEY.EQ.'e') THEN
         CALL GSENAB(CHOICE,ALFAKEY,DISABLE)
         CALL GSENAB(STROKE ,1,DISABLE)
         X0 = T1(TOTPOINTS)
         Y0 = T2(TOTPOINTS)
         IT2(1) = TOTPOINTS
         CALL GDDMSG(10,' ',IOUT,ROUT,COUT)
         RETURN
      ELSEIF(KEY.EQ.'S'.OR.KEY.EQ.'s') THEN
         CALL GSMOVE(T1(1),T2(1))
         DO 46 I=2,TOTPOINTS
            CALL GSLINE(T1(I),T2(I))
 46         CONTINUE
      ELSEIF(KEY.EQ.'Q'.OR.KEY.EQ.'q') THEN
         WRITE(COUT,'(I5)') TOTPOINTS
         CALL GDDMSG(5,'    TOTAL POINTS: '//COUT,IOUT,ROUT,COUT)
      ELSEIF(KEY.EQ.'K'.OR.KEY.EQ.'k') THEN
         IF(KSTROKE.EQ.1) THEN
            KSTROKE = 0
         ELSE
            KSTROKE = 1
            ENDIF
         CALL GSENAB(CHOICE,ALFAKEY,DISABLE)
         CALL GSENAB(STROKE ,1,DISABLE)
         X0 = T1(TOTPOINTS)
         Y0 = T2(TOTPOINTS)
         GO TO 40
      ELSEIF(KEY.EQ.'N'.OR.KEY.EQ.'n') THEN
         CALL GDDMSG(9,' ',IOUT,ROUT,COUT)
      ELSEIF(TOTPOINTS.EQ.MAXP) THEN
         WRITE(COUT,'(I5)') MAXP
         CALL GDDMSG(5,' MAXIMUM REACHED: '//COUT,IOUT,ROUT,COUT)
      ELSE
         CALL FSALRM
         ENDIF
      KIO = 1
      GO TO 45
*
    5 CONTINUE
* --- entree d'un texte --------------------------------- (s.p. GETEXT)
C      PRINT*,'ITRIBM:GETEXT'
C     EN ENTREE
C       T1(1)=X DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       T2(1)=Y DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       STRING(1:IT1(1)) = TEXTE NON EDITABLE A IMPRIMER
C       IT1(1)=NOMBRE DE CARACTERES DU TEXTE NON EDITABLE A IMPRIMER
C       IT2(1)=NOMBRE DE CARACTERES MAXI A ENTRER
C       IT3(1)=NOMBRE DE CARACTERES DU TEXTE EDITABLE INITIAL
C       STRING(IT1(1)+1:IT1(1)+IT3(1))=TEXTE EDITABLE INITIAL
C     EN SORTIE
C       T3(1),T3(2)=X,Y DE LA FIN DU TEXTE ENTRE
C       IT3(1)=NOMBRE DE CARACTERES ENTRES
C       STRING(IT1(1)+1:IT1(1)+IT3(1))=TEXTE ENTRE
* ---------------------------------------------------------------------
      CALL FSQURY(2,1,21,FLAGS)
      IS_DEVICE = FLAGS(14)
      IF(IS_DEVICE.EQ.-1) THEN
        PAUSE 'ITRIBM> NO STRING DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
      XDX = 100.*FLOAT(FLAGS(7))/FLOAT(FLAGS(5))
      YDY = 100.*FLOAT(FLAGS(8))/FLOAT(FLAGS(6))
      X = T1(1)
      Y = T2(1)
      NTXTOUT = IT1(1)
      MTXTIN  = IT2(1)
      ITXT = NTXTOUT + 1
      NTXT = NTXTOUT + MTXTIN
      STRING(ITXT:NTXT) = ' '
      CALL GSCM(3)
      CALL GSCB(XDX,YDY)
      CALL GSCHAR(X,Y,NTXTOUT,STRING)
*
      CALL GDDMSG(2,' ',IOUT,ROUT,COUT)
      CALL GDDMSG(5,' STRING VALUE ? ',IOUT,ROUT,COUT)
      X = X + NTXTOUT*XDX
      MTXTM = (XMAX - XDX - X)/XDX
      BUF = ' '
      CALL GSISTR(1,1,X,Y,MTXTM,BUF)
      CALL GSIDVI(LITERAL,1,1,1)
      CALL GSENAB(LITERAL ,1,ENABLE)
50    CALL FSALRM
51    CALL GSREAD(1,IDEV,IDEVID)
      IF(IDEV.NE.LITERAL) GO TO 51
         CALL GSQSTR(MTXTIN,STRING(ITXT:NTXT),ICPOS)
      CALL GSENAB(LITERAL ,1,DISABLE)
*
      DO 52 J=NTXT,ITXT,-1
         IF(STRING(J:J).NE.' ') GO TO 53
         MTXTIN = MTXTIN - 1
52       CONTINUE
*
53    IT3(1)= MTXTIN
      T3(1) = X + MTXTIN*XDX
      T3(2) = Y
      CALL GDDMSG(10,' ',IOUT,ROUT,COUT)
      RETURN
 
 
    6 CONTINUE
* --- entree d'un nombre -------------------------------- (s.p. GETNUM)
C     EN ENTREE
C       T1(1)=X DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       T2(1)=Y DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       STRING(1:IT1(1)) = TEXTE A IMPRIMER
C       IT1(1)=NOMBRE DE CARACTERES DU TEXTE A IMPRIMER
C       IT2(1)=TYPE DU NOMBRE A ENTRER ( 0 ENTIER, 1 REEL, 2 BOOLEEN)
C       IT2(2)= CONTRAINTE
C                 0=PAS DE CONTRAINTE
C                 1 CONTRAINTES MIN ET MAX SUR LES NOMBRES
C                    LES CONTRAINTES SE TROUVENT DANS:
C                   IT3(1)=MIN, IT3(2)=MAX POUR ENTIERS
C                   T3(1) =MIN, T3(2) =MAX POUR LES REELS
C
C     EN SORTIE
C       SUIVANT LE TYPE:
C       IT3(3)= NOMBRE ENTIER OU BOOLEEN (0=TRUE, 1=FALSE)
C        T3(3)= NOMBRE REEL
C       SI L'UTILISATEUR TAPE (RC) ON NE MODIFIE PAS LES VARIABLES EN
c       OUT
C      PRINT*,'ITRIBM:GETNUM'
* ---------------------------------------------------------------------
      CALL FSQURY(2,1,21,FLAGS)
      IS_DEVICE = FLAGS(14)
      IF(IS_DEVICE.EQ.-1) THEN
        PAUSE 'ITRIBM> NO STRING DEVICE AVAILABLE FOR THIS TERMINAL.'
        RETURN
        ENDIF
      XDX = 100.*FLOAT(FLAGS(7))/FLOAT(FLAGS(5))
      YDY = 100.*FLOAT(FLAGS(8))/FLOAT(FLAGS(6))
      X = T1(1)
      Y = T2(1)
      NTXTOUT = IT1(1)
      MTXTIN  = 80
      ITXT =  1
      NTXT =  MTXTIN
      BUF = ' '
      CALL GSCM(3)
      CALL GSCB(XDX,YDY)
      CALL GSCHAR(X,Y,NTXTOUT,STRING)
*
      CALL GDDMSG(2,' ',IOUT,ROUT,COUT)
      CALL GDDMSG(5,' NUMBER VALUE ? ',IOUT,ROUT,COUT)
      X = X + NTXTOUT*XDX
      MTXTM = (XMAX - XDX - X)/XDX
60    BUF = ' '
      CALL GSISTR(1,1,X,Y,MTXTM,BUF)
      CALL GSIDVI(LITERAL,1,1,1)
      CALL GSENAB(LITERAL ,1,ENABLE)
      CALL FSALRM
61    CALL GSREAD(1,IDEV,IDEVID)
      IF(IDEV.NE.LITERAL) GO TO 61
         CALL GSQSTR(MTXTIN,BUF,ICPOS)
      CALL GSENAB(LITERAL ,1,DISABLE)
*
      DO 62 J=NTXT,ITXT,-1
         IF(BUF(J:J).NE.' ') GO TO 63
         MTXTIN = MTXTIN - 1
62       CONTINUE
*
63    IF(MTXTIN.EQ.0)  RETURN
      IF(IT2(1).EQ.0)THEN
C       ENTIER
        READ(BUF(1:MTXTM),*) IT3(3)
        IF(IT2(2).EQ.0)THEN
C         PAS DE CONTRAINTES
        ELSE
C         CONTRAINTES
          IF(IT3(3).LT.IT3(1).OR.IT3(3).GT.IT3(2))THEN
C           PRINT*,'GETNUM NOMBRE HORS DES LIMITES'
C    +            ,' (MIN=',IT3(1),' MAX=',IT3(2),'), RECOMMENCEZ|'
        CALL GDDMSG(5,'    ERROR: NUMBER OUT OF LIMITS.',IOUT,ROUT,COUT)
            GOTO 60
          ENDIF
        ENDIF
      ELSEIF(IT2(1).EQ.1)THEN
C       REAL
        READ(BUF(1:MTXTM),*) T3(3)
        IF(IT2(2).EQ.0)THEN
C         PAS DE CONTRAINTES
        ELSE
C         CONTRAINTES
          IF(T3(3).LT.T3(1).OR.T3(3).GT.T3(2))THEN
C           PRINT*,'GETNUM NOMBRE HORS DES LIMITES'
C    +            ,' (MIN=',T3(1),' MAX=',T3(2),'), RECOMMENCEZ|'
        CALL GDDMSG(5,'    ERROR: NUMBER OUT OF LIMITS.',IOUT,ROUT,COUT)
            GOTO 60
          ENDIF
        ENDIF
      ELSEIF(IT2(1).EQ.2)THEN
C       BOOL
        IF(    BUF(1:1).EQ.'Y'
     +     .OR.BUF(1:1).EQ.'y'
     +     .OR.BUF(1:1).EQ.'O'
     +     .OR.BUF(1:1).EQ.'o'
     +     .OR.BUF(1:1).EQ.'0'
     +     .OR.BUF(1:1).EQ.'T'
     +     .OR.BUF(1:1).EQ.'t'
     +     .OR.BUF(1:2).EQ.'.T'
     +     .OR.BUF(1:2).EQ.'.t'
     +     .OR.BUF(1:3).EQ.'.T.'
     +     .OR.BUF(1:3).EQ.'.t.'
     +  )THEN
          IT3(3)=0
        ELSE
          IT3(3)=1
        ENDIF
      ENDIF
      CALL GDDMSG(10,' ',IOUT,ROUT,COUT)
      RETURN
 
    7 CONTINUE
* --- entree d'une identification ----------------------- (s.p. GETHIT)
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
* ---------------------------------------------------------------------
      IT1(1) = -1
      IT1(2) = -1
      RETURN
 
    8 CONTINUE
* --- dimension de la surface entree -------------------- (s.p. SZSCRI)
C     TAILLE DE LA TABLETTE EN C.M. DANS T1
* ---------------------------------------------------------------------
      T1(1) = XMIN
      T1(2) = XMAX
      T1(3) = YMIN
      T1(4) = YMAX
      RETURN
 
9     CONTINUE
C     RENVOIE DANS IT1(1) LE NOMBRE TOUCHES DE LA SOURIS
C             DANS IT2(*) LES CODES ENTIERS DE CES TOUCHES OU 0 SI CODE
      IT1(1)=2
      DO I=1,IT1(1)
        IT2(I)=ICHAR(MOUSEV(I))
      ENDDO
      RETURN
      END
