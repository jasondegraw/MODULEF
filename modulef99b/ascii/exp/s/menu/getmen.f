      SUBROUTINE GETMEN(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
C ======================================================================
C BUT : RETOURNER LE RESULTAT D'UN POINTAGE SUR ECRAN
C ======================================================================
C ENTREE : NEANT
C SORTIE :
C     X,Y   ( SELON LE CAS ) =
C           = COORDONNEES DU POINTAGE DANS LE MASQUE 2D SI POINTE DANS
C             FENETRE GRAPHIQUE CORRESPONDANTE
C           = COORDONNEES EN CM SUR ECRAN SINON
C     NUFEG ( SELON LE CAS ) =
C           = 0 SI ON N'A PAS POINTE DANS UNE FENETRE GRAPHIQUE
C           = NUMERO DE LA FENETRE GRAPHIQUE SINON
C     NUFEN ( SELON LE CAS ) =
C           = NUMERO DE LA FENETRE INTERACTIVE POINTEE SI LE POINTAGE
C             A ETE FAIT SUR UN ITEM DU MENU
C           = -( NUMERO DE LA FENETRE INTERACTIVE POINTEE ) SI ON A
C             POINTE DANS UNE FENETRE MAIS A UN ENDROIT VIDE
C           = 0 SI ON N'A PAS POINTE DANS UNE FENETRE INTERACTIVE
C     ITEM = CHAINE DE CARACTERES CONTENANT L'ITEM POINTE
C     CODE = CODE ASSOCIE AU MENU ('*' SI ON A CLIQUE SUR L'ARBRE )
C     NUITEM = NUMERO DE CODE ENTIER DE L'ITEM
C     ITEARB = POSITION DU POINTE DANS L'ARBRE A PARTIR DU BAS
C            = 0 SI ON N'A PAS POINTE DANS L'ARBRE
C     CAR  = CARACTERE UTILISE POUR LE POINTAGE
C !! CAS PARTICULIER:
C     SI ON TAPE LE CARACTER '>' ON FAIT UNE ENTREE DIRECTE SUR FENDIR
C     ON INTRODUIT ALORS UNE CHAINE DE CARATERES
C     DANS CE CAS
C     * SI L'ITEM EXISTE DANS L'UN DES MENUS AFFICHES ALORS AU RETOURS
C        ON AURA UNE SORTIE STANDARD
C     * SINON : ITEM CONTIENDRA LA CHAINE TAPEE
C               NUFEN = NUFEG = ITEARB = NUITEM = 0
C               CODE = '>>>'
C               CAR = '>'
C     * UNE CHAINE VIDE NE PERMET PAS DE SORTIR DE CE SOUS PROGRAMME
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA AVRIL 1988
C ======================================================================
C
C ======================================================================
C === INCLUDE DES VARIABLES ET DES COMMONS DE L'INTERACTIF
C ======================================================================
      PARAMETER(MAXFEN=4,MAXMEN=60,MAXITE=25,MAXGME=150)
      INTEGER NBFEIN
      REAL XMINFE(MAXFEN),XMAXFE(MAXFEN),YMINFE(MAXFEN),YMAXFE(MAXFEN)
      REAL HAUTXT(MAXFEN)
      INTEGER NBRMEN(MAXFEN),ITEICD(MAXGME,MAXITE)
      LOGICAL ISACT(MAXGME,MAXITE),MEMOFE(MAXFEN)
      CHARACTER*20 NOMMEN(MAXFEN,MAXMEN)
      INTEGER NUMMEN(MAXFEN,MAXMEN)
      INTEGER ITEMEN(MAXGME)
      CHARACTER*20 EXPITE(MAXGME,MAXITE)
      CHARACTER*20 ITEHLP(MAXGME,MAXITE)
      INTEGER NIVARB(MAXFEN)
      CHARACTER*20 ARBRE(MAXFEN,MAXITE)
      INTEGER NIVTXT(MAXFEN),MENAFF(MAXFEN)
      COMMON/INTNUM/NBFEIN,XMINFE,XMAXFE,YMINFE,YMAXFE,NUMMEN,ITEMEN,
     +              NIVARB,NBRMEN,HAUTXT,NIVTXT,MENAFF
      COMMON/INTCAR/NOMMEN,EXPITE,ARBRE
      COMMON/INTHLP/ITEHLP
      COMMON/INTADD/MEMOFE,ISACT,ITEICD
C
      PARAMETER ( MAXFEG=100 , SEPAR=2.5)
      INTEGER NBFEGR
      REAL XMINFG(MAXFEG),XMAXFG(MAXFEG),YMINFG(MAXFEG),YMAXFG(MAXFEG)
      REAL XMINMG(MAXFEG),XMAXMG(MAXFEG),YMINMG(MAXFEG),YMAXMG(MAXFEG)
      COMMON/INTGRA/NBFEGR,XMINFG,XMAXFG,YMINFG,YMAXFG,
     +                     XMINMG,XMAXMG,YMINMG,YMAXMG
      COMMON/INPGRA/ HAUTXG(MAXFEG),XTEXTG(MAXFEG),YTEXTG(MAXFEG)
      LOGICAL ACTFEN(MAXFEN),ACTGRA(MAXFEG),ACTITE(MAXFEN,MAXITE),SON
      INTEGER FENDIR
      COMMON/INTLOG/ACTFEN,ACTGRA,ACTITE,SON,FENDIR,VIDE(98)
      PARAMETER ( MAXPRO = 10 )
      CHARACTER*20 MMITEM(MAXPRO),MMCODE(MAXPRO),MENFIL(MAXGME),
     +MENPER(MAXGME)
      INTEGER MMNUIT(MAXPRO),MMNUFE
      COMMON / ARBORC / MMITEM,MMCODE,MENFIL,MENPER
      COMMON / ARBORI / MMNUIT,MMNUFE,MMNIVP
C ======================================================================
      CHARACTER*(*) ITEM,CODE
      CHARACTER*20 NOMM,NOM2
      CHARACTER*1 CAR
      LOGICAL SEEITE
C     CARACTERES ASSOCIES AUX TOUCHES DE LA SOURIS
      CHARACTER*1 MOUSE(8)
      INTEGER NBB,TAB(8)

      include 'key_board.ins'

C
      ITEM = ' '
      CODE = ' '
      NUFEG = 0
C
      IF ( MMNIVP .NE. 0 ) THEN
C        === LA PILE N'EST PAS VIDE ===
         NUFEN = MMNUFE
         ITEARB = 0
         ITEM = MMITEM(MMNIVP)
         CODE = MMCODE(MMNIVP)
         NUITEM = MMNUIT(MMNIVP)
         MMNIVP = MMNIVP - 1
         CAR = ' '
         RETURN
      ENDIF
C
C
C     NOMBRE DE TOUCHES DE LA SOURIS ET LES CARACT
      CALL INQCRC(NBB, TAB)
      DO 600 I=1,MIN(NBB,8)
        MOUSE(I)=CHAR(TAB(I))
600   CONTINUE
    6 CONTINUE
      CALL GETXYC(X,Y,CAR)
C
C >>>      IF ( CAR .EQ. '>' ) THEN
C ((((
      IF(CAR.NE.MOUSE(1).AND.CAR.NE.MOUSE(2).AND.CAR.NE.MOUSE(3))THEN
C ))))
C        === ON FAIT UNE ENTREE DIRECTE ===
         CALL EFFFEG(FENDIR)
C ((((   
         IF(CAR.EQ.REDRAW)THEN
            ITEM='>AFF'  
         ELSE  
           ITEM(1:1) = CAR
           CALL INPTXT(FENDIR,'> '//CAR ,ITEM(2:))
C ))))
C >>>         CALL INPTXT(FENDIR,'> ',ITEM)
         ENDIF
         CAR = ' '
         CALL CORREC(ITEM)
         L = LENSTR(ITEM)
         IF ( L .EQ. 0 ) THEN
            CALL EFFFEG(FENDIR)
            GOTO 6
         ENDIF
C        === L'ITEM EST IL DANS L'UN DES MENUS AFFICHES ? ===
         DO 3 I = 1 , NBFEIN
            IF ( ACTFEN(I) ) THEN
C              === FENETRE ACTIVE ===
               NUMENU = MENAFF(I)
               NGMENU = NUMMEN(I,NUMENU)
               NBITE = ITEMEN(NGMENU)
C
               DO 5 J = 1 , NBITE
                  IF ( ITEHLP(NGMENU,J) .EQ. ITEM ) THEN
C                    === C'EST UN ITEM DU MENU ===
                     NUFEN = I
                     ITEM = EXPITE(NGMENU,J)
                     CODE = ITEHLP(NGMENU,J)
                     NUITEM = ITEICD(NGMENU,J)
                     ITEARB = 0
                     RETURN
                  ENDIF
    5          CONTINUE
C
            ENDIF
    3    CONTINUE
C        === ITEM INEXISTANT DANS LES MENUS AFFICHES ===
C        === L'ITEM CORRESPOND-IL A UN CODE ===
         NBMEN = 0
         DO 14 I = 1 , NBFEIN
            NBMEN = NBMEN + NBRMEN(I)
   14    CONTINUE
C
         DO 7 NUGLO = 1 , NBMEN
            NBRITE = ITEMEN(NUGLO)
            DO 8 NUITE = 1 , NBRITE
               IF ( ITEHLP(NUGLO,NUITE) .EQ. ITEM ) THEN
C                 === CODE RETROUVE ===
                  MMNIVP = 1
                  MMITEM(1) = EXPITE(NUGLO,NUITE)
                  MMCODE(1) = ITEM
                  MMNUIT(1) = ITEICD(NUGLO,NUITE)
C                 === RECHERCHE DU NOM DE MENU ===
                  DO 9 I = 1 , NBFEIN
                     NBR = NBRMEN(I)
                     DO 10 J = 1 , NBR
                        IF ( NUMMEN(I,J) .EQ. NUGLO ) THEN
C                          === MENU RETROUVE ===
                           NOMM = NOMMEN(I,J)
                           MMNUFE = I
                           MMNIVP = MMNIVP + 1
                           MMITEM(MMNIVP) = NOMM
                           NIVAR = NIVARB(MMNUFE)
                           ITEARB = NIVAR
                           GOTO 11
                        ENDIF
   10                CONTINUE
    9             CONTINUE
                  CALL TILT
C
   11             CONTINUE
C                 === L'ARBORESCENCE ===
C                 === LA DESTINATION EST CONTENU DANS MM*(1)
C                 === NOM DU MENU DE DESTINATION = NOMM (NUGLO)
C                 === FENETRE D'ACTION = MMNUFE
                  MMNIVP = 1
                  NOM2 = NOMM
   12             CONTINUE
C                 === EST IL DANS L'ARBRE ===
                  DO  16 I = 1 , NIVAR
                     IF ( ARBRE(MMNUFE,I) .EQ. NOM2 ) THEN
C                       === ON A RETROUVE L'ELEMENT DANS L'ARBRE ===
                        MMNIVP = MMNIVP + 1
                        MMITEM(MMNIVP) = NOM2
                        ITEARB = NIVAR - I + 1
                        NOM2 = ' '
                        NOM2 = '*$RACINE'
                        GOTO 17
                     ENDIF
C
                     IF ( SEEITE(ARBRE(MMNUFE,I),NOM2) ) THEN
C                       === ON A RETROUVE L'ELEMENT DANS LE MENU ===
                        MMNIVP = MMNIVP + 1
                        MMITEM(MMNIVP) = NOM2
                        MMNIVP = MMNIVP + 1
                        MMITEM(MMNIVP) = ARBRE(MMNUFE,I)
                        ITEARB = NIVAR - I + 1
                        NOM2 = ' '
                        NOM2 = '*$RACINE'
                        GOTO 17
                     ENDIF
   16             CONTINUE
   17             CONTINUE
C
                  IF ( NOM2 .NE. '*$RACINE' ) THEN
                     MMNIVP = MMNIVP + 1
                     MMITEM(MMNIVP) = NOM2
                     DO 15 I = 1 , NBMEN
                        IF ( MENFIL(I) .EQ. NOM2 ) THEN
                           NOM2 = MENPER(I)
                           GOTO 12
                        ENDIF
   15                CONTINUE
                     IF ( SON ) CALL BIP(1)
                     CALL EFFFEG(FENDIR)
                     CALL PRTEXT(FENDIR,' > ARBRE INCOMPLET')
                     MMNIVP = 0
                     GOTO 6
                  ENDIF
C                 === DANS LA PILE ON A LA SUCCESSION DES ITEMS ===
C                 === COMPLEMENT DE LA PILE ===
                  DO 13 I = 2 , MMNIVP - 1
                     MMNUIT(I) = NUMITE(MMITEM(I),MMITEM(I+1))
                     IF (MMNUIT(I) .EQ. 0 ) THEN
                        IF (SON) CALL BIP(1)
                        CALL EFFFEG(FENDIR)
                        CALL PRTEXT(FENDIR,'> ARBRE NON CORRECTE')
                        MMNIVP = 0
                        GOTO 6
                     ENDIF
                     CALL QELFEN(MMITEM(I+1),NUFEN1,NUMEN1,NUGLO1)
                     CALL QELFEN(MMITEM(I),  NUFEN2,NUMEN2,NUGLO2)
                     IF ( NUFEN1 .EQ. 0 .OR. NUFEN2 .EQ. 0 ) THEN
                        IF ( SON ) CALL BIP(1)
                        CALL EFFFEG(FENDIR)
                        CALL PRTEXT(FENDIR,'> ARBORESCENCE INCORRECTE')
                        MMNIVP = 0
                        GOTO 6
                     ENDIF
                     MMCODE(I) = ITEHLP(NUGLO1,MMNUIT(I))
                     MMNUIT(I) = ITEICD(NUGLO1,MMNUIT(I))
   13             CONTINUE
C                 === L'ARBORESCENCE EST CONSTITUE ===
C                 === PREPARATION DES PARAMETRES DE SORTIE ===
                  NUFEN = MMNUFE
                  IF ( ITEARB .EQ. 0 ) THEN
C                    === EN FAIT PAS D'ARBORESCENCE DANS 
C                        CETTE FENETRE ==
                     ITEM = MMITEM(1)
                     CODE = MMCODE(1)
                     NUITEM = MMNUIT(1)
                     MMNIVP = 0
                     RETURN
                  ENDIF
                  ITEM = MMITEM(MMNIVP)
                  MMNIVP = MMNIVP - 1
                  CODE = '*'
                  RETURN
               ENDIF
    8       CONTINUE
    7    CONTINUE
         IF ( SON ) CALL BIP(1)
         CALL EFFFEG(FENDIR)
         CALL PRTEXT(FENDIR,'>> MOT CLE INCONNU')
         GOTO 6
      ENDIF
C ================================================================
C
      ITEARB = 0
C
      DO 1 I = 1 , NBFEIN
         IF ( .NOT. ACTFEN(I) ) GOTO 1
         IF ( X.GT.XMINFE(I) .AND. X.LT.XMAXFE(I) .AND.
     +        Y.GT.YMINFE(I) .AND. Y.LT.YMAXFE(I)       ) THEN
C           === ON EST DANS UNE FENETRE ===
            NUFEN = I
            HAULIN = HAUTXT(NUFEN) + HAUTXT(NUFEN)/SEPAR
C
            IF ( Y .LT. YMAXFE(I)-NIVTXT(NUFEN)*HAULIN ) THEN
C              === ZONE VIDE ===
               NUFEN = -NUFEN
               NUFEG = 0
               RETURN
            ENDIF
C
            NDIV = INT( (YMAXFE(NUFEN)-Y) / HAULIN ) + 1
C
            IF ( NDIV .LE. NIVARB(NUFEN) ) THEN
C              === ELEMENT DE L'ARBRE ===
               ITEM = ARBRE(NUFEN,NDIV)
               CODE = '*'
               ITEARB = NIVARB(NUFEN) - NDIV + 1
               NUITEM = 0
               NUFEG = 0
               RETURN
            ENDIF
C
C           === ON A POINTE SUR UN ITEM DE L'ARBRE ===
            NUITEM = NDIV - NIVARB(NUFEN)
            NUGLO = NUMMEN(NUFEN,MENAFF(NUFEN))
            ITEM = EXPITE(NUGLO,NUITEM)
            CODE = ITEHLP(NUGLO,NUITEM)
            NUITEM = ITEICD(NUGLO,NUITEM)
            NUFEG = 0
            RETURN
         ENDIF
    1 CONTINUE
C
C === ON N'A PAS POINTE DANS UNE FENETRE INTERACTIVE ===
      NUFEN = 0
      CODE = '*'
C
      DO 2 I = 1 , NBFEGR
         IF ( .NOT. ACTGRA(I) ) GOTO 2
         IF ( X.GT.XMINFG(I) .AND. X.LT.XMAXFG(I) .AND.
     +        Y.GT.YMINFG(I) .AND. Y.LT.YMAXFG(I)       ) THEN
C           === ON EST DANS UNE FENETRE GRAPHIQUE ===
            NUFEG = I
C           === CALCUL DE LA POSITION EN CM DANS CETTE FENETRE ===
C            X = X - XMINFG(NUFEG)
C            Y = Y - YMINFG(NUFEG)
C           === CALCUL DE L'ORIGINE DU MASQUE DANS LA FENETRE
C
            RAPMX = XMINMG(NUFEG) / ( XMINMG(NUFEG) - XMAXMG(NUFEG) )
            RAPMY = YMINMG(NUFEG) / ( YMINMG(NUFEG) - YMAXMG(NUFEG) )
C
            XO = RAPMX*(XMAXFG(NUFEG)-XMINFG(NUFEG)) + XMINFG(NUFEG)
            YO = RAPMY*(YMAXFG(NUFEG)-YMINFG(NUFEG)) + YMINFG(NUFEG)
C           === NOUVELLES COORDONNEES ===
            X = X - XO
            Y = Y - YO
C
C           === CALCUL DES COORDONNEES DANS LE MASQUE ===
            RAPMFX = ( XMINMG(NUFEG) - XMAXMG(NUFEG) ) /
     +               ( XMINFG(NUFEG) - XMAXFG(NUFEG) )
C
            RAPMFY = ( YMINMG(NUFEG) - YMAXMG(NUFEG) ) /
     +               ( YMINFG(NUFEG) - YMAXFG(NUFEG) )
C
            X = X * RAPMFX
            Y = Y * RAPMFY
            RETURN
         ENDIF
    2 CONTINUE
C
C === POINTE EXTERIEUR ===
      NUFEG = 0
      END
