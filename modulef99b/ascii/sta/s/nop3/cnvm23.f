      SUBROUTINE CNVM23(M,XM,NOMFIC,NFDATA,DETAIL,IOPT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER LES DONNEES POUR MA2D3D
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IOPT  : 0 APPEL DIRECT ( VIA MA2D3W VIA MA2DXX )
C          1 APPEL INDIRECT ( VIA APNO3W VIA APN3XX )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4
      LOGICAL ISORT,ITEST,DETAIL
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DIMENSION M(*),XM(*)
  100 FORMAT(1X,78('*')/' CREATION CONVERSATIONNELLE DES DONNEES POUR',
     +                  ' MA2D3D '/1X,78('*')/)
  110 FORMAT(' --  NOM DU FICHIER DE DONNEES A CREER ?')
  120 FORMAT(' --  NOM DU FICHIER ET NIVEAU DE LA S.D.E. NOPO (2D) ? ')
  121 FORMAT(' --  PARAMETRE D''IMPRESSION              (IMPRE) '/
     +       '     NIVEAU DE LA S.D.E NOPO 2D          (NINOPE) '/
     +       '     NIVEAU DE LA S.D.S NOPO 3D          (NINOPS) ')
  125 FORMAT(' --  IMPRE  NINOPE NINOPS ? ')
  130 FORMAT(' --  NOM DU FICHIER ET NIVEAU DE LA S.D.S. NOPO (3D) ? ')
  140 FORMAT(' --  COTE DE LA FACE INFERIEURE            (ZINF) ')
  145 FORMAT(' --  ZINF ? ')
  150 FORMAT(' --  PARAMETRE DE MONTEE DU MAILLAGE      (IZSUP) '/
     +       '     0 : MONTEE VERTICALE DU MAILLAGE 2D '/
     +       '     1 : LA SECTION INFERIEURE EST LE MAILLAGE 2D '/
     +       '       LA SECTION SUPERIEURE EST DONNEE PAR SUBROUTINE '/
     +       '       LES SECTIONS INTERMEDIAIRES ETANT INTERPOLEES '/
     +       '     2 : LES SECTIONS SONT DONNEES PAR SUBROUTINE ')
  155 FORMAT(' --  IZSUP ? ')
  160 FORMAT(' --  COTE DE LA FACE SUPERIEURE            (ZSUP) ')
  165 FORMAT(' --  ZSUP ? ')
  190 FORMAT(' --  NOMBRE DE SECTIONS                   (NBSEC) ')
  195 FORMAT(' --  NBSEC ? ')
  200 FORMAT(' --  DECOUPAGE DES ARETES VERTICALES      (IDECV) '/
     +       '     0 : POINTS EQUIDISTANTS '/
     +       '     1 : POINTS NON EQUIDISTANTS DONNES A LA MAIN ')
  205 FORMAT(' --  IDECV ? ')
  210 FORMAT(' --  REFERENCE DE LA FACE INFERIEURE      (NRINF) ')
  215 FORMAT(' --  NRINF ? ')
  220 FORMAT(' --  REFERENCE DE LA FACE SUPERIEURE      (NRSUP) ')
  225 FORMAT(' --  NRSUP ? ')
  230 FORMAT(' --  NOMBRE DE REFERENCES A TRANSMETTRE AUX FACES '/
     +       '     VERTICALES                          (NNREFV) ')
  235 FORMAT(' --  NNREFV ? ')
  240 FORMAT(' --  CORRESPONDANCE                     NANOV(.)) ')
  245 FORMAT(' --  NANOV ( ANCIEN ET NOUVEAU ) ',I6,' COUPLES ? ')
  250 FORMAT(' --  LES ',I6,' COTES INTERMEDIAIRES    (ZINT(.)) ')
  255 FORMAT(' --  ZINT(.) ? ')
  260 FORMAT(' --  NOMBRE DE REFERENCES TRANSMISES A LA FACE '/
     +       '     SUPERIEURE                          (NNREFS) ')
  265 FORMAT(' --  NNREFS ? ')
  270 FORMAT(' --  CORRESPONDANCE                    (NANOS(.)) ')
  275 FORMAT(' --  NANOS ( ANCIEN ET NOUVEAU ) ',I6,' COUPLES ? ')
  280 FORMAT(' --  OPTION DE TRANSMISSION DES REFERENCES (IREF)    '/
     +       '   1 : DESSUS  : REF FACES   3D = NRSUP       '/
     +       '       ------    REF ARETES  3D = NRSUP       '/
     +       '                 REF SOMMETS 3D = NRSUP       '/
     +       '       DESSOUS : IDEM AVEC LE NUMERO NRINF           '/
     +       '       -------                                       '/
     +       '       FACES LATERALES : ( SAUF LES ITEMS COMMUNS AU '/
     +       '       ---------------     DESSUS(DESSOUS) )         '/
     +       '                 REF  FACES  3D <==  REF ARETES 2D   '/
     +       '                 REF ARETES  3D <==  REF SOMMETS 2D  '/
     +       '                 REF SOMMETS 3D  =   REF ARETES 3D   '/
     +       '       CETTE TRANSMISSION SE FERA VIA NANOV(2,NNREFV)')
  281 FORMAT('    OU : '/
     +        '   2 : DESSUS  : REF FACES   3D  =  NRSUP       '/
     +        '       ------    REF ARETES  3D <== REF ARETES 2D    '/
     +        '                  VIA NANOS(2,NNREFS) SINON = NRSUP  '/
     +        '                 REF SOMMETS 3D <== REF SOMMETS 2D   '/
     +        '                  VIA NANOS(2,NNREFS) SINON = NRSUP  '/
     +        '       DESSOUS : IDEM AVEC LE NUMERO NRINF           '/
     +        '       -------    OU VIA NANOI(2,NNREFI)             '/
     +        '       FACES LATERALES : ( SAUF LES ITEMS COMMUNS AU '/
     +        '       ---------------     DESSUS(DESSOUS) )         '/
     +        '              REF  3D  <==  REF 2D ( COMME IREF = 1 )'/
     +        '       CETTE TRANSMISSION SE FERA VIA NANOV(2,NNREFV)')
  285 FORMAT(' --  IREF ? ')
  290 FORMAT(' --  PARAMETRE D''IMPRESSION              (IMPRE) ')
  295 FORMAT(' --  IMPRE ? ')
  300 FORMAT(' --  NOMBRE DE REFERENCES TRANSMISES A LA FACE '/
     +       '     INFERIEURE                          (NNREFI) ')
  305 FORMAT(' --  NNREFI ? ')
  310 FORMAT(' --  CORRESPONDANCE                    (NANOI(.)) ')
  315 FORMAT(' --  NANOI ( ANCIEN ET NOUVEAU ) ',I6,' COUPLES ? ')
  320 FORMAT(' --  VOULEZ VOUS DONNER LES ',I4,' XYZ23',
     +          ' COMME FONCTIONS INTERPRETEES (OUI-NON) ?')
  330 FORMAT(' ** JOINDRE A L''EXECUTION LA FONCTION XYZ23 POUR',
     +          ' DECRIRE LA FACE SUPERIEURE ')
  340 FORMAT(' ** JOINDRE A L''EXECUTION LA FONCTION XYZ23 POUR',
     +          ' DECRIRE LES',I4,' COUCHES ')
  500 FORMAT(2I6,T41,'$ OPTION IMPRE')
  510 FORMAT(1X,A,T41,'$ NOM DU FICHIER'/1X,I6,T41,'$ ET NIVEAU',A)
  520 FORMAT(2I6,T41,'$ NIVEAU 2D ET 3D')
  530 FORMAT(I6,T41,'$ IZSUP')
  540 FORMAT(E15.7,T41,'$ ZINF')
  550 FORMAT(E15.7,T41,'$ ZSUP')
  560 FORMAT(I6,T41,'$ NPOINT')
  570 FORMAT(2I6,T41,'$ NBSEC  IDECV')
  580 FORMAT(3I6,T41,'$ IREF  NRINF  NRSUP')
  590 FORMAT(3I6,T41,'$ NNREFV  NNREFI  NNREFS ')
  600 FORMAT(2I6,T41,'$ I  NANOV(I)')
  610 FORMAT(2I6,T41,'$ I  NANOI(I)')
  620 FORMAT(2I6,T41,'$ I  NANOS(I)')
  630 FORMAT(E15.7,T41,'$ COTE INTERMEDIAIRE')
  640 FORMAT(I6,T41,'$ 1 SI  FONCTIONS INTERPRETEES ')
C
C    LECTURE DES DONNEES
C    -------------------
      IF ( IOPT .EQ. 0 ) THEN
C     ---  APPEL DIRECT  ---
C
C    AFFECTATION DU FICHIER DE DONNEES
C    ---------------------------------
         WRITE (IMPRIM,110)
         CALL LIBCAR(NOMFIC)
         NOMFIS = NOMFIC
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIS(NFDATA,NOMFIC,' ',0)
         IF ( DETAIL ) WRITE (IMPRIM,290)
         WRITE (IMPRIM,295)
         CALL LIBENT(IMPRE)
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,120)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPE)
         WRITE (NFDATA,500) IOPT,IMPRE
         WRITE (NFDATA,510) NOMFIC,NINOPE,'  S.D.E. 2D'
         WRITE (IMPRIM,130)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPS)
         WRITE (NFDATA,510) NOMFIC,NINOPS,'  S.D.S 3D'
         IBACK = IBACK + 5
      ELSE
C     ---  APPEL INDIRECT  ---
         NOMFIS = NOMFIC
         IF ( DETAIL ) WRITE (IMPRIM,121)
         WRITE (IMPRIM,125)
         CALL LIBENT(IMPRE)
         CALL LIBENT(NINOPE)
         CALL LIBENT(NINOPS)
         WRITE (NFDATA,500) IOPT,IMPRE
         WRITE (NFDATA,520) NINOPE,NINOPS
         IBACK = IBACK + 2
      END IF
C
      IF ( DETAIL ) WRITE (IMPRIM,150)
      WRITE (IMPRIM,155)
      CALL LIBENT(IZSUP)
      WRITE (NFDATA,530) IZSUP
      IBACK = IBACK + 1
      IF ( IZSUP .LT. 2 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,140)
         WRITE (IMPRIM,145)
         CALL LIBRSP(ZINF)
         WRITE (NFDATA,540) ZINF
         IBACK = IBACK + 1
         IF ( IZSUP .EQ. 0 ) THEN
            IF ( DETAIL ) WRITE (IMPRIM,160)
            WRITE (IMPRIM,165)
            CALL LIBRSP(ZSUP)
            WRITE (NFDATA,550) ZSUP
            IBACK = IBACK + 1
         END IF
      END IF
C
      NPOINT = 2
      WRITE (NFDATA,560) NPOINT
      IBACK = IBACK + 1
C
      IF ( DETAIL ) WRITE (IMPRIM,190)
      WRITE (IMPRIM,195)
      CALL LIBENT(NBSEC)
      IDECV = 0
      IF ( NBSEC .GT. 2 ) THEN
         IF ( IZSUP .LT. 2 ) THEN
            IF ( DETAIL ) WRITE (IMPRIM,200)
            WRITE (IMPRIM,205)
            CALL LIBENT(IDECV)
                             ELSE
            IDECV = 1
         END IF
      END IF
      WRITE (NFDATA,570) NBSEC,IDECV
      IBACK = IBACK + 1
C
      IF ( DETAIL ) WRITE (IMPRIM,280)
      IF ( DETAIL ) WRITE (IMPRIM,281)
      WRITE (IMPRIM,285)
      CALL LIBENT(IREF)
      IF ( DETAIL ) WRITE (IMPRIM,210)
      WRITE (IMPRIM,215)
      CALL LIBENT(NRINF)
      IF ( DETAIL ) WRITE (IMPRIM,220)
      WRITE (IMPRIM,225)
      CALL LIBENT(NRSUP)
      WRITE (NFDATA,580) IREF,NRINF,NRSUP
      IBACK = IBACK + 1
      NNREFS = 0
      NNREFI = 0
      IF ( IREF .EQ. 2 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,300)
         WRITE (IMPRIM,305)
         CALL LIBENT(NNREFI)
         IF ( DETAIL ) WRITE (IMPRIM,260)
         WRITE (IMPRIM,265)
         CALL LIBENT(NNREFS)
      END IF
      IF ( DETAIL ) WRITE (IMPRIM,230)
      WRITE (IMPRIM,235)
      CALL LIBENT(NNREFV)
      WRITE (NFDATA,590) NNREFV,NNREFI,NNREFS
      IBACK = IBACK + 1
C
C    ADRESSAGE ET LECTURE DU TABLEAU NANO DE CORRESPONDANCE
C    ENTRE ANCIENS ET NOUVEAUX NUMEROS DE REFERENCE
C    ----------------------------------------------
      IF ( NNREFV .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,240)
         WRITE (IMPRIM,245) NNREFV
         DO 2 I=1,NNREFV
            CALL LECTU2(1,NOLD,NNEW)
            WRITE (NFDATA,600) NOLD,NNEW
            IBACK = IBACK + 1
    2    CONTINUE
      END IF
      IF ( NNREFI .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,310)
         WRITE (IMPRIM,315) NNREFI
         DO 3 I=1,NNREFI
            CALL LECTU2(1,NOLD,NNEW)
            WRITE (NFDATA,610) NOLD,NNEW
            IBACK = IBACK + 1
    3    CONTINUE
      END IF
      IF ( NNREFS .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,270)
         WRITE (IMPRIM,275) NNREFS
         DO 4 I=1,NNREFS
            CALL LECTU2(1,NOLD,NNEW)
            WRITE (NFDATA,620) NOLD,NNEW
            IBACK = IBACK + 1
    4    CONTINUE
      END IF
C
C    ADRESSAGE ET LECTURE DU TABLEAU DES COTES INTERMEDIAIRES
C    --------------------------------------------------------
      IF ( IDECV .EQ. 1  .AND.  IZSUP .LT. 2 ) THEN
         LZINT   = NBSEC - 2
         IF ( DETAIL ) WRITE (IMPRIM,250) LZINT
         WRITE (IMPRIM,255)
         DO 5 I=1,LZINT
            CALL LIBRSP(COTE)
            WRITE (NFDATA,630) COTE
            IBACK = IBACK + 1
    5    CONTINUE
      END IF
      IF ( IZSUP .GT. 0 ) THEN
C
C        SUBROUTINE XYZ23
C        ----------------
         IF ( IZSUP .GT. 0 ) THEN
            IF ( IZSUP .EQ. 1 ) THEN
               NFONC = - 1
               NBRE  = 1
            ELSE
               NFONC = 1
               NBRE  = NBSEC
            END IF
   10       WRITE (IMPRIM,320) NBRE
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 10
            IF ( ITEST ) THEN
               ICOUR = 1
               WRITE (NFDATA,640) ICOUR
               IBACK = IBACK + 6 * NBRE + 1
               ICHOIX = 0
               CALL MA2DIN(M,NFDATA,NFONC,NBRE,ICHOIX,IBACK)
            ELSE
               ICOUR = 0
               WRITE (NFDATA,640) ICOUR
               IBACK = IBACK + 1
               IF ( NFONC .EQ. - 1 ) WRITE (IMPRIM,330)
               IF ( NFONC .EQ.   1 ) WRITE (IMPRIM,340) NBRE
            END IF
         END IF
      END IF
      NOMFIC = NOMFIS
      IF (IOPT .EQ. 0) CLOSE (NFDATA)
      END
