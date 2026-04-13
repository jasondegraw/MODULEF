      PROGRAM TESTME
C ======================================================================
C BUT: PROGRAMME TEST DE LA BIBLIOTHEQUE MENU DE MODULEF
C ======================================================================
C
      INTEGER IPAR(10)
      CHARACTER*20 ITEM,CODE,MENU,MEN,CD,NEWIT,NEWCOD,INQFEN,PER,CAR*1
     +            ,STRING*72
      REAL LARG,HAUT,XMAFE,XMIFE,YMAFE,YMIFE,YINTF,YMENU,YINTM,XINT,X,Y,
     +     TAILLE
      INTEGER NUFEG,NUFEN,ITERM,I,ITEARB,ICOLNF,ICODE
      LOGICAL ETAT,ISAMEN
C=============================================================
      COMMON/UNITES/LECT,IMPR,INTERA,IMPFIC,IBIDON(28)
      INTEGER LECT,IMPR,INTERA,IMPFIC,IBIDON
      INTEGER LM
      PARAMETER(LM=10000)
      COMMON SUPTAB(LM)
      INTEGER SUPTAB
      LOGICAL MODULF
      PARAMETER(MODULF=.TRUE.)
C
C
      CALL ESPION('TESTME')
      IF(.NOT.MODULF)THEN
        LECT=5
        IMPR=6
      ELSE
        CALL INITIS(SUPTAB,LM,0,0)
        IMPR=IINFO('I')
        LECT=IINFO('L')
      ENDIF
C
C === DECLARATON DU TERMINAL ===
      ITERM = 0
      CALL DEFDEV(ITERM,IPAR(1),IPAR(7),STRING)
C === INITIALISATION DE L'INTERACTIF ===
      CALL INIINT(.TRUE.,2)
      CALL MEMORY(1,'ON',' ')
C === DEFINITION DES FENETRES ===
      CALL SZSCRN(XMIFE,XMAFE,YMIFE,YMAFE)
      LARG = XMAFE - XMIFE
      HAUT = YMAFE - YMIFE
C
C == SHEMA DE L'ECRAN :
C
C     [---------------------------------------------][----------]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][ FENETRE  ]
C     [               ( DESSIN )                    ][  MENU    ]
C     [                                             ][   1      ]
C     [           FENETRE GRAPHIQUE NUMERO 1        ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][----------]
C     [                                             ][          ]
C     [---------------------------------------------][ FENETRE  ]
C     [              FENETRE GRAPHIQUE              ][  MENU    ]
C     [               NUMERO 2                      ][   2      ]
C     [---------------------------------------------][----------]
C
C
      XINT  = XMAFE - LARG/5.
      YINTF = YMIFE + HAUT/7.
      YINTM = YMIFE + HAUT/4.
C     === DEFINITION DES FENETRES CONTENANT LES MENUS:
      CALL DEFFEN(1,XINT,XMAFE,YINTM,YMAFE)
      CALL DEFFEN(2,XINT,XMAFE,YMIFE,YINTM)
C     === DEFINITION DES FENETRES GRAPHIQUES:
      CALL DEFMFG(1,XMIFE,XINT,YINTF,YMAFE,XMIFE,XINT,YINTF,YMAFE)
      CALL DEFMFG(2,XMIFE,XINT,YMIFE,YINTF,XMIFE,XINT,YMIFE,YINTF)
C
C === ADAPTATION DE LA TAILLE DES CARACTERES AUX DIMENSIONS DE L'ECRAN:
      YMENU = YMAFE - YINTF
      TAILLE = YMENU / 50.
      CALL FENTXT(1,TAILLE)
      CALL FENTXT(2,TAILLE)
      CALL FENTXG(1,TAILLE*2.)
      CALL FENTXG(2,TAILLE*1.5)
C
C === CONSTRUCTION DES MENUS DE LA FENETRE 1 ===
C     < ON N'UTILISE PAS LE CODE ENTIER: ON LE MET A 0 PARTOUT >
      CALL MENFEN('PRINCIPAL',1,'*$RACINE')
      CALL ADDMEN('PRINCIPAL', 'PETIT DEJEUNER', 'PDEJ' ,0 )
      CALL ADDMEN('PRINCIPAL', 'DEJEUNER',       'DEJ'  ,0 )
      CALL ADDMEN('PRINCIPAL', 'DINER',          'DIN'  ,0 )
C
      CALL MENFEN('PETIT DEJEUNER',1,'PRINCIPAL')
      CALL ADDMEN('PETIT DEJEUNER', 'CAFE',         'CAFE'  ,0 )
      CALL ADDMEN('PETIT DEJEUNER', 'THE',          'THE'   ,0 )
      CALL ADDMEN('PETIT DEJEUNER', 'CONFITURE',    'CONF'  ,0 )
      CALL ADDMEN('PETIT DEJEUNER', 'FROMAGE',      'FRO'   ,0 )
      CALL ADDMEN('PETIT DEJEUNER', 'JUS DE FRUIT', 'JDF'   ,0 )
C
      CALL MENFEN('DEJEUNER',1,'PRINCIPAL')
      CALL ADDMEN('DEJEUNER', 'ENTREE',         'ENT'     ,0 )
      CALL ADDMEN('DEJEUNER', 'PLAT CHAUD',     'PCHAUD'  ,0 )
      CALL ADDMEN('DEJEUNER', 'DESSERT',        'DESSERT' ,0 )
C
      CALL MENFEN('DINER',1,'PRINCIPAL')
      CALL ADDMEN('DINER', 'ENTREE',         'ENT'     ,0 )
      CALL ADDMEN('DINER', 'PLAT CHAUD',     'PCHAUD'  ,0 )
      CALL ADDMEN('DINER', 'PLAT FROID',     'PFROID'  ,0 )
      CALL ADDMEN('DINER', 'DESSERT',        'DESSERT' ,0 )
C
      CALL MENFEN('ENTREE',1,'DEJEUNER')
      CALL ADDMEN('ENTREE', 'SALADE',                'SAL' ,0 )
      CALL ADDMEN('ENTREE', 'TOMATES',               'TOM' ,0 )
      CALL ADDMEN('ENTREE', 'THON + PATATE',         'THO' ,0 )
      CALL ADDMEN('ENTREE', 'OEUF + MAYONNAISE',     'OEU' ,0 )
C
      CALL MENFEN('PLAT CHAUD',1,'DEJEUNER')
      CALL ADDMEN('PLAT CHAUD', 'STEAK FRITES',            'STE'   ,0 )
      CALL ADDMEN('PLAT CHAUD', 'POULET FRITES',           'POU'   ,0 )
      CALL ADDMEN('PLAT CHAUD', 'ENTRECOTE',               'ENTRCO',0 )
      CALL ADDMEN('PLAT CHAUD', 'CANARD LAQUE',            'CAN'   ,0 )
      CALL ADDMEN('PLAT CHAUD', 'COUSCOUS',                'COUS'  ,0 )
      CALL ADDMEN('PLAT CHAUD', 'SPAGHETTI',               'SPA'   ,0 )
      CALL ADDMEN('PLAT CHAUD', 'PIZZA',                   'PIZ'   ,0 )
C
      CALL MENFEN('PLAT FROID',1,'DINER')
      CALL ADDMEN('PLAT FROID', 'JAMBON',               'JAM'   ,0 )
      CALL ADDMEN('PLAT FROID', 'LANGOUSTE',            'LAN'   ,0 )
C
      CALL MENFEN('DESSERT',1,'DEJEUNER')
      CALL ADDMEN('DESSERT', 'GLACE 2 BOULES',        'GL*2'    ,0 )
      CALL ADDMEN('DESSERT', 'GLACE 3 BOULES',        'GL*3'    ,0 )
      CALL ADDMEN('DESSERT', 'BANANA SPLIT',          'BANSP'   ,0 )
      CALL ADDMEN('DESSERT', 'FRUIT',                 'FRU'     ,0 )
      CALL ADDMEN('DESSERT', 'PATISSERIE',            'PAT'     ,0 )
C
C === CONSTRUCTION DU MENU DE CONTROLE DE LA FENETRE 2 ===
      CALL MENFEN('FIN',2,' ')
      CALL ADDMEN('FIN', 'DETRUIRE ITEM',                 'DET'   ,0 )
      CALL ADDMEN('FIN', 'AJOUTER ITEM',                  'AJOU'  ,0 )
      CALL ADDMEN('FIN', 'REMPLACER ITEM',                'REMP'  ,0 )
      CALL ADDMEN('FIN', 'AJOUTER MENU',                  'NEWM'  ,0 )
      CALL ADDMEN('FIN', 'CHANGER NOM MENU',              'CHN'   ,0 )
      CALL ADDMEN('FIN', 'INITIALISER MENU',              'INIT'  ,0 )
      CALL ADDMEN('FIN', 'VIDER LE MENU',                 'VID'   ,0 )
      CALL ADDMEN('FIN', 'EFFACE ECRAN',                  'EFF'   ,0 )
      CALL ADDMEN('FIN', 'AU REVOIR',                     'CHIAO' ,0 )
C
C === INITIALISATION DE LA RACINE DE L'ARBRE DE LA FENETRE 1 ===
      CALL ADDARB(1,'PRINCIPAL')
C
C === AFFICHAGE DES MENUS  ===
      CALL AFFMEN('PRINCIPAL')
      CALL AFFMEN('FIN')
C     === PETITS MESSAGES ===
      CALL EFFFEG(1)
      ICOLNF = 1
      CALL LIGH3(0,0,ICOLNF)
      CALL PRTEXT(1,'BIENVENUE AU RESTO ELECTRONIQUE')
      CALL CRRET(1)
C
      CALL EFFFEG(2)
      CALL PRTEXT(2,'>> CHOISISSEZ VOTRE MENU')
C
C === ACTIVATION DES FENETRES ===
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
      CALL DACTIV('G',2)
C
    1 CONTINUE
C === SAISIE
      CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,ICODE,ITEARB,CAR)
C
C === ANALYSE DE LA SAISIE ===
C
      IF ( ITEARB .NE. 0 ) THEN
C        === ON A CLIQUE QUELQUE PART DANS L'ARBRE ===
         DO 2 I = 1 , ITEARB - 1
            CALL SUBARB(1)
    2    CONTINUE
         CALL AFFMEN(ITEM)
C
      ELSE IF ( NUFEN .EQ. 2 ) THEN
C        === ON A CLIQUE DANS LA FENETRE MENU 2 ===
         IF ( CODE .EQ. 'CHIAO' ) THEN
            CALL ENDDEV(ABS(ITERM))
            STOP
         ENDIF
C
         CALL ALLCOD(2,CODE)
C
         IF ( CODE .EQ. 'DET' ) THEN
C           === DETRUIRE UN ITEM DU MENU AFFICHE ===
            CALL EFFFEG(1)
            MENU = INQFEN(1)
            CALL INPTXT(1,'CODE DE L''ITEM A DETRUIRE: ',CD)
            CALL SUBMEN(MENU,CD)
C
         ELSE IF ( CODE .EQ. 'REMP' ) THEN
C           === REMPLACER UN ITEM PAR UN AUTRE ===
            CALL EFFFEG(1)
            MENU = INQFEN(1)
            CALL INPTXT(1,'CODE DE L''ITEM A REMPLACER:',CD)
            CALL INPTXT(1,'NOUVEL ITEM  :',NEWIT)
            CALL INPTXT(1,'NOUVEAU CODE :',NEWCOD)
            CALL RMVMEN(MENU,CD,NEWIT,NEWCOD,0)
C
         ELSE IF ( CODE .EQ. 'VIDE' ) THEN
C              === VIDER LE CONTENU D'UN MENU ===
            MENU = INQFEN(1)
            CALL DELMEN(MENU)
C
         ELSE IF ( CODE .EQ. 'AJOU' ) THEN
C           === AJOUTER UN ITEM DANS LE MENU AFFICHE ===
            CALL EFFFEG(1)
            MENU = INQFEN(1)
            CALL INPTXT(1,'ITEM A AJOUTER :',NEWIT)
            CALL INPTXT(1,'CODE DE L''ITEM :',NEWCOD)
            CALL ADDMEN(MENU,NEWIT,NEWCOD,0)
C
         ELSE IF ( CODE .EQ. 'NEWM' ) THEN
C           === CREATION D'UN NOUVEAU MENU ===
            CALL EFFFEG(1)
            CALL INPTXT(1,'NOM DU MENU :',MENU)
            CALL INPTXT(1,'NOM DU PERE :',PER)
            CALL MENFEN(MENU,1,PER)
C
        ELSE IF ( CODE .EQ. 'CHN' ) THEN
C           === CHANGER LE NOM D'UN MENU ===
            CALL EFFFEG(1)
            CALL INPTXT(1,'ANCIEN NOM DU MENU :',MENU)
            CALL INPTXT(1,'NOUVEAU NOM        :',MEN)
            CALL INPTXT(1,'NOUVEAU PERE       :',PER)
            CALL CHAMEN(MENU,MEN,PER)
C
        ELSE IF ( CODE .EQ. 'INIT' ) THEN
C           === DESACTIVER TOUS LES ITEMS D'UN MENU  ===
            CALL EFFFEG(1)
            CALL INPTXT(1,'QUEL MENU:',MENU)
            CALL MEMORY(1,'INIT',MENU)
C
         ELSE IF ( CODE .EQ. 'EFF' ) THEN
C           === EFFACER L'ECRAN GRAPHIQUE ===
            CALL EFFFEG(1)
        ENDIF
C
        CALL ETECOD(2,CODE)
C
      ELSE IF ( ISAMEN(ITEM,NUFEN) ) THEN
C        === C'EST UN SOUS-MENU; ITEM CONTIENT LE NOM DE CE SOUS-MENU===
         CALL ADDARB(1,ITEM)
         CALL AFFMEN(ITEM)
C
      ELSE
C        === C'EST UN ITEM FINAL --> ON L'IMPRIME ===
         CALL INVCOD(1,CODE,ETAT)
         IF ( ETAT ) THEN
            CALL LIGH3(0,0,ICOLNF)
            CALL PRTEXT(1,ITEM)
            CALL CRRET(1)
         ENDIF
      ENDIF
C
      GOTO 1
      END
