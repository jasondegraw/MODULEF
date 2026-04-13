      SUBROUTINE TOUTW(M,DM,LM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE TOUT LES CONV ...
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      DIMENSION M(*)
      DOUBLE PRECISION DM(*),VALCLD
      COMPLEX VALCLC
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20
      LOGICAL ITEST,ISORT,DETAIL
      EXTERNAL FXY,FFRONT,VALCLR,VALCLD,XYZ23,XYZ33,F2D3D,TEMPS
C
  999 FORMAT(/' QUELQUES INFORMATIONS ( OUI-NON ) ?')
 1000 FORMAT(//' ******  PREPROCESSEUR GENERAL  ****** '//
     +         ' IL PERMET L''ACTIVATION DE DIFFERENTES TACHES .'/
     +         ' CHAQUE TACHE EST REPEREE PAR UN NOM '/
     +         ' ** TAPER LES 2 PREMIERS CARACTERES DU NOM CHOISI'/
     +         ' POUR AVOIR LE MENU DETAILLE : TAPER  ME  OU  MENU'/
     +         ' POUR AVOIR ENSUITE UN MENU BREF : TAPER  PA  OU ',
     +         'PAS_DE_DETAILS'//)
C     ------   5001 : MENU GENERAL   ------
 5001 FORMAT(/
     +' MAILLER - DESSINER - INTERPOLER  - DONNEES       - CALCULS'/
     +' LIMITES - RESOUDRE - CONTRAINTES - ASSEMBLER     - TRANSITOIRE'/
     +' PROPRE  - FLUX     - IMPRIMER    - UTILITAIRES - MENU DETAILLE '
     +,'- PAS DE DETAILS'/
     +' FINIR ?'
     +/' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION  ')
C     ------   5002 : MENU GENERAL EN DETAIL   ------
 5002 FORMAT(/' MAILLER    : GEOMETRIE ET TOUTES MODIFICATIONS '
     +/' DESSINER   : TRACE LE MAILLAGE ET LES RESULTATS '/
     +' INTERPOLER : AJOUTE L''INTERPOLATION A LA GEOMETRIE '/
     +' DONNEES    : DECRIT LA MANIERE DONT ON FOURNIRA LES DONNEES '/
     +' CALCULS    : CREE LES TABLEAUX ELEMENTAIRES '/
     +' LIMITES    : DECRIT LES CONDITIONS AUX LIMITES FORCEES '/
     +' RESOUDRE   : RESOUD LE SYSTEME '/
     +' CONTRAINTES: CALCULE LES CONTRAINTES '/
     +' FLUX       : CALCULE DES FLUX OU TEMPERATURE (ELEMENTS MIXTES)'/
     +' ASSEMBLER  : ASSEMBLE LE(S) MATRICE(S) ET LE SECOND MEMBRE'/
     +' TRANSITOIRE: CALCULE LES SOLUTIONS D''UN PROBLEME PARABOLIQUE',
     +' (CAS CONSTANT )'/
     +' PROPRE     : CALCULE LES VALEURS ET VECTEURS PROPRES '/
     +' IMPRIMER   : IMPRIME SUR PAPIER LE CONTENU D''UNE S.D.'/
     +' UTILITAIRES: AUTRES UTILITAIRES '/
     +' MENU (DETAILLE)  : LISTE DETAILLEE DES OPTIONS '/
     +' PAS (DE DETAILS) : LISTE RAPIDE DES OPTIONS '//
     +' FINIR      : FINIT LA RECHERCHE ( ** STOP ** ) '/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------ 102I : SOUS MOT 1 , MOT 02 , I=1 RAPIDE , I=2 DETAIL   ---
C     ------ 1011-1012 : SOUS MOT 1 , MOT 1   ------
 1011 FORMAT(/' BIDIM   - TRIDIM  - COUCHES  - UTILITAIRES  - FIN ?')
 1012 FORMAT(/' BIDIM      : MAILLEUR 2D '/
     +' TRIDIM     : MAILLEUR 3D '/
     +' COUCHES    : EMPILE UN MAILLAGE 2D POUR FAIRE UN MAILLAGE 3D'/
     +' UTILITAIRES: MODIFICATIONS , RECOLLEMENTS , EXTRACTION , ',
     + 'IMAGE , TESTS '
     +/' FINIR      : FIN DES MAILLEURS'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   1021-1022 : SOUS MENU DU MOT 2 DU MENU   ------
C     ------   0021-0022 :  MOT 2   ------
   20 FORMAT(/' BIDIM   - TRIDIM    - FIN ?')
   21 FORMAT(/
     +' MAILLAGE OU DEFORME  - ISOVALEURS - CONTRAINTES - VITESSES'/
     +' POINTS   - FONCTIONS - SURFACE    - ELASTO      - PRESSION'/
     +' BCOUPE   - FLUX OU TEMPERATURE (MIXTE)          - FINIR ? ')
   22 FORMAT(/' MAILLAGE   : TRACE DU MAILLAGE OU DE SA DEFORMEE '/
     +' ISOVALEURS : TRACE DES ISOVALEURS 2D  ( DIFFERENTS CHOIX )'/
     +' CONTRAINTES: TRACE DES CONTRAINTES 2D ( DIFFERENTS CHOIX )'/
     +' VITESSES   : TRACE DES VITESSES 2D'/
     +' POINTS     : TRACE DES POINTS CARACTERISTIQUES 2D'/
     +' FONCTIONS  : TRACE DE FONCTION A UNE VARIABLE'/
     +' SURFACE    : TRACE DE FONCTION A DEUX VARIABLES'/
     +' ELASTO     : TRACE DE ZONES PLASTIQUES'/
     +' PRESSION   : TRACE DES COURBES ISOPRESSION'/
     +' BCOUPE     : TRACE DE COUPE DE B 2D'/
     +' FINIR      : FIN DES TRACES'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
   23 FORMAT(/
     +' MAILLAGE OU DEFORME  - ISOVALEURS - CONTRAINTES - VITESSES'
     +/' FINIR ?')
   24 FORMAT(/' MAILLAGE   : TRACE DU MAILLAGE OU DE SA DEFORMEE '/
     +' ISOVALEURS : TRACE DES ISOVALEURS 3D  ( DIFFERENTS CHOIX )'/
     +' VITESSES   : TRACE DES VITESSES 3D'/
     +' FINIR      : FIN DES TRACES'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
   26 FORMAT(/' GENERAL(VIA MAIL ET COOR)    - CONSTANT(VIA NOPO) - ',
     +          ' FINIR ? ')
C     ------   4011-4012 : MOT 1 - SOUS MOT 4   ------
 4011 FORMAT(/' MODIFICATIONS : TRANSLATION , SYMETRIE , ROTATION..'/
     +        ' RECOLLEMENTS  : RECOLLER 2 MAILLAGES'/
     +        ' NOEUDS        : AJOUT DES NOEUDS'/
     +        ' DEFORMEE      : MAILLAGE + DEPLACEMENTS'/
     +        ' TETRAEDRES    : COUPER EN TETRAEDRES'/
     +        ' MINIMISER     : RENUMEROTATION ( NOEUDS , ELEMENTS )'/
     +        ' COUPER        : DECOUPER CHAQUE ELEMENT'/
     +        ' SURFACE       : SURFACE  3D A PARTIR DE MAILLAGE 2D'/
     +        ' EXTRAIRE      : LES REFERENCES DES ARETES (2 D) OU',
     +        '  DES FACES (3 D)'/
     +        ' IMPRIMER      : IMPRESSION D''UNE SD NOPO'/
     +        ' NUMERO        : POINTS , ARETES , FACES REFERENCES'/
     +        ' VERIFIER      : AIRE , VOLUME DES ELEMENTS'/
     +        ' NGEOM         : TRANSFORMER UNE NOPO 3D EN GEOM'/
     +        ' GNOP          : TRANSFORMER UNE GEOM EN NOPO'/
     +        ' FINIR         : FIN DES UTILITAIRES DE MAILLAGE'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
 4012 FORMAT(/
     +' MODIFICATIONS - RECOLLEMENTS - NOEUDS - DEFORMEE  - TETRAEDRES'/
     +' MINIMISER     - COUPER    - SURFACE   -  IMPRIMER - NUMERO'/
     +' VERIFIER      - NGEOM     - GNOP      -  EXTRAIRE  - FINIR ?')
C     ------   0051-0052 : MOT 5   ------
   51 FORMAT(/' GENERAL    - CONSTANT    -  FINIR ? ')
   52 FORMAT(/' GENERAL  : LES DONNEES SONT QUELCONQUES '/
     +' CONSTANT : ELLES SONT CONSTANTES PAR MATERIAUX ET FRONTIERES'/
     +' FINIR    : FIN DES CALCULS ELEMENTAIRES'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   0071-0072 : MOT 7   ------
   71 FORMAT(/' CHOLESKY   - CROUT       -  FRONTAL    -  GRADIENT ',
     +'   -  FINIR ? ')
   72 FORMAT(/' CHOLESKY : METHODE DE CHOLESKY ( SEQUENTIEL )'/
     +' CROUT    : METHODE DE CROUT ( '' )'/
     +' FRONTAL  : METHODE FRONTALE ( '' )'/
     +' GRADIENT : METHODES DU GRADIENT CONJUGUE ( '' )'/
     +' FINIR    : FIN DES RESOLUTIONS'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   0091-0092 : MOT 9   ------
   91 FORMAT(/' PROFIL     - MORSE       - ATRI          - FINIR ? ')
   92 FORMAT(/' PROFIL   : MATRICE STOCKEE SOUS FORME PROFIL   ( MUA  )'
     +/' MORSE    : MATRICE STOCKEE SOUS FORME   MORSE ( AMAT ) '/
     +' ATRI     : MATRICE STOCKEE SOUS FORME TRI-SUP ( ATRI ) '/
     +' FINIR    : FIN DES ASSEMBLAGES'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   0111-0112 : MOT 11   ------
  111 FORMAT(/' CALCULS     - VECTEURS       - VALEURS     - FINIR ? ')
  112 FORMAT(/' CALCULS  : APPEL DES ALGORITHMES DE CALCULS'/
     +' VECTEURS : METTRE UN OU PLUSIEURS VECTEURS DANS UNE SD B'/
     +' VALEURS  : TRACE LES VALEURS PROPRES '/
     +' FINIR    : FIN DES TRAITEMENT DES VVPR '/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   0131-0132 : MOT 13   ------
  131 FORMAT(/' PROCEDURE - B     -    TAE    -   AUTRES   -  FINIR ?')
  132 FORMAT(/' PRO    : INTERROGER LA BASE DES PROCEDURES'/
     +        ' B      : UTILITAIRES CONCERNANT UNE SD B'/
     +        ' TAE    : UTILITAIRES CONCERNANT UNE SD TAE'/
     +        ' AUTRES : UTILITAIRES CONCERNANT D''AUTRES SUJETS'/
     +        ' FINIR  : FIN DES UTILITAIRES'/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   1131-1132 : MOT 13 SOUS MOT 1   ------
 1131 FORMAT(/' UNION  - MAXIMUM - CHANGEMENT - CONSTRUIRE - SYMETRIE'/
     +        ' FINIR')
 1132 FORMAT(/' UNION      : CONCATENER 2 SD B '/
     +        ' MAXIMUM    : LISTER LES EXTREMA D''UNE B '/
     +        ' CHANGEMENT : B SEQUENTIEL EN DIRECT OU INVERSE '/
     +        ' CONSTRUIRE : CONSTRUIRE UNE SD B A LA MAIN '/
     +        ' SYMETRIE   : CONSTRUIRE LA SYMETRIQUE D''UNE SD B'/
     +        ' FINIR      : FIN DES UTILITAIRES TRAITANT UN SD B '/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   2131-2132 : MOT 13 SOUS MOT 2   ------
 2131 FORMAT(/' SYMETRIE  - CHANGEMENT  - FINIR ?')
 2132 FORMAT(/' SYMETRIE   : TAE SYMETRIQUE ==> NON SYMETRIQUE '/
     +        ' CHANGEMENT : TAE SIMPLE PRECISION EN DOUBLE OU INVERSE'/
     +        ' FINIR      : FIN DES UTILITAIRES TRAITANT UNE SD TAE '/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
C     ------   3131-3132 : MOT 13 SOUS MOT 3   ------
 3131 FORMAT(/' COOR - DEFINIR  - ELASTO  - FORCES  - TESTS  - FINIR ?')
 3132 FORMAT(/' COOR    : CONSTRUIRE LA SD COOR DES NOEUDS '/
     +        ' DEFINIR : ECRIRE LE SD DE DEFINITION D''UN ELEMENT'/
     +        ' ELASTO  : PROBLEME D''ELASTOPLASTICITE'/
     +        ' FORCES  : CALCUL DES FORCES D''INTERFACE'/
     +        ' TESTS   : ENCHAINEMENT POUR LE TEST D''UN SEUL ELEMENT'/
     +        ' FINIR   : FIN DES UTILITAIRES '/
     +' ** TAPER LES 2 PREMIERS CARACTERES DE L''OPTION CHOISIE '/)
 5003 FORMAT(' %% ERREUR DE CHOIX  ')
C
      DETAIL = .FALSE.
      WRITE (IMPRIM,999)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ITEST ) WRITE (IMPRIM,1000)
    1 CONTINUE
      IMPRIM = IINFO('IMPRIMANTE INITIALE')
    2 CONTINUE
C     ==> MENU PRINCIPAL :             ---------------------------------
      WRITE (IMPRIM,5001)
      CALL LIBMAJ(NOMPRO)
      IF ( NOMPRO(1:2) .EQ. 'ME' ) THEN
         DETAIL = .TRUE.
         WRITE (IMPRIM,5002)
      ELSE IF ( NOMPRO(1:2) .EQ. 'PA' ) THEN
C        ==> DETAILS OU NON            ---------------------------------
         DETAIL = .FALSE.
      ELSE IF ( NOMPRO(1:2) .EQ. 'MA' ) THEN
C        ==> MAILLAGE                  ---------------------------------
 9001    CONTINUE
         IF ( DETAIL ) WRITE (IMPRIM,1012)
         WRITE (IMPRIM,1011)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:2) .EQ. 'BI' ) THEN
            CALL APNOPW(M,FFRONT)
         ELSE IF ( NOMPRO(1:2) .EQ. 'TR' ) THEN
            CALL APNO3W(M,XYZ23,XYZ33,F2D3D)
         ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
            ICALL  = 0
            NFDATA = 0
            CALL MA23DW(M,M,ICALL,NFDATA,IBACK,XYZ23,XYZ33)
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE IF ( NOMPRO(1:2) .EQ. 'UT' ) THEN
C           ==> MAILLAGE ==> UTILITAIRES         -----------------------
 9401       CONTINUE
            IF ( DETAIL ) WRITE (IMPRIM,4011)
            WRITE (IMPRIM,4012)
            CALL LIBMAJ(NOMPRO)
            IF ( NOMPRO(1:2) .EQ. 'MO') THEN
               CALL MODNOW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'RE' ) THEN
               CALL RECOLW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'NO' ) THEN
               CALL ADPNOW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'DE' ) THEN
               CALL DEFNOW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'TE' ) THEN
               CALL DTRI3W(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'MI' ) THEN
               CALL GIBBSW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
               CALL RETRIW(M,FFRONT)
            ELSE IF ( NOMPRO(1:2) .EQ. 'SU' ) THEN
               CALL TN2D3W(M,F2D3D)
            ELSE IF ( NOMPRO(1:2) .EQ. 'VE' ) THEN
               CALL GEODEW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'NU' ) THEN
               CALL REFPOW(M)
               CALL REFNOW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'NG' ) THEN
               CALL NOPGEW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'GN' ) THEN
               CALL GEONOW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'IM' ) THEN
               CALL IMNOPW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'EX' ) THEN
               CALL TRCOAW(M,M,M)
            ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
               GO TO 9001
            ELSE
               WRITE (IMPRIM,5003)
            END IF
            GO TO 9401
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9001
      ELSE IF ( NOMPRO(1:2) .EQ. 'DE' ) THEN
C        ==>   DESSINER                ---------------------------------
   25    WRITE(IMPRIM,20)
         CALL LIBMAJ(NOMPRO)
         IF (NOMPRO .EQ. 'BI') THEN
           IF ( DETAIL ) WRITE (IMPRIM,  22)
 9002       CONTINUE
            WRITE (IMPRIM,  21)
            CALL LIBMAJ(NOMPRO)
           IF ( NOMPRO(1:2) .EQ. 'MA'  .OR.  NOMPRO(1:2) .EQ. 'DE' )
     +        THEN
 9005         WRITE(IMPRIM,26)
              CALL LIBMAJ(NOMPRO)
              IF (NOMPRO(1:2) .EQ. 'CO') THEN
                IPAS = 1
                CALL TRNOPW(M,M,M,IPAS)
              ELSE IF ( NOMPRO(1:2) .EQ. 'GE' ) THEN
                IPAS = 1
                CALL TRMACW(M,M,M,IPAS)
              ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
                GOTO 9002
              ELSE
                WRITE (IMPRIM,5003)
              ENDIF
                GOTO 9005
           ELSE IF ( NOMPRO(1:2) .EQ. 'IS' ) THEN
              IPAS = 1
              CALL TRMACW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
              IPAS = 1
              CALL TRSTRW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'VI' ) THEN
              IPAS = 1
              CALL TRMACW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'PO' ) THEN
              IPAS = 1
              CALL TRPOIW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'FO' ) THEN
              IPAS = 1
              CALL TRACOW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'SU' ) THEN
              CALL VIS3DW(M,LM,FXY)
           ELSE IF ( NOMPRO(1:2) .EQ. 'EL' ) THEN
              IPAS = 1
              CALL TRSTRW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'FL' ) THEN
              IPAS = 1
              CALL TRSTRW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'PR' ) THEN
              IPAS = 1
              CALL ISOPIW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'BC' ) THEN
              IPAS = 1
              CALL TRMACW(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
              GO TO 25
           ELSE
              WRITE (IMPRIM,5003)
           END IF
           GO TO 9002
         ELSE IF (NOMPRO(1:2) .EQ. 'TR') THEN
           IF ( DETAIL ) WRITE (IMPRIM,  24)
 9003      WRITE(IMPRIM,23)
           CALL LIBMAJ(NOMPRO)
           IF ( NOMPRO(1:2) .EQ. 'MA'  .OR.  NOMPRO(1:2) .EQ. 'DE' )
     +         THEN
 9004         WRITE(IMPRIM,26)
              CALL LIBMAJ(NOMPRO)
              IF (NOMPRO(1:2) .EQ. 'CO') THEN
                IPAS = 1
                CALL TRNOPW(M,M,M,IPAS)
              ELSE IF ( NOMPRO(1:2) .EQ. 'GE' ) THEN
                IPAS = 1
                CALL TRMC3W(M,M,M,IPAS)
              ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
                GOTO 9003
              ELSE
                WRITE (IMPRIM,5003)
              ENDIF
              GOTO 9004
           ELSE IF ( NOMPRO(1:2) .EQ. 'IS' ) THEN
              IPAS = 1
              CALL TRMC3W(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:2) .EQ. 'VI' ) THEN
              IPAS = 1
              CALL TRMC3W(M,M,M,IPAS)
           ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
              GO TO 25
           ELSE IF ( NOMPRO(1:1) .EQ. 'CO' ) THEN
              WRITE (IMPRIM,999) ' EN COURS DE DEVELLOPEMENT  (96)'
              GO TO 25
           ELSE
              WRITE (IMPRIM,5003)
           END IF
           GO TO 9003
        ENDIF
      ELSE IF ( NOMPRO(1:2) .EQ. 'IN' ) THEN
C           ==>   INTERPOLER           ---------------------------------
         CALL COMACW(M,FFRONT)
      ELSE IF ( NOMPRO(1:2) .EQ. 'DO' ) THEN
C           ==>   DONNEES              ---------------------------------
         CALL COFOMW(M,M)
      ELSE IF ( NOMPRO(1:2) .EQ. 'CA' ) THEN
C          ==>   CALCULS               ---------------------------------
         IF ( DETAIL ) WRITE (IMPRIM,  52)
 9105    CONTINUE
         WRITE (IMPRIM,  51)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:2) .EQ. 'GE' ) THEN
            CALL THELAW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
            CALL THELCW(M,M)
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9105
      ELSE IF ( NOMPRO(1:2) .EQ. 'LI' ) THEN
C          ==>   LIMITES               ---------------------------------
         CALL COBDCW(M,M,M,VALCLR,VALCLD,VALCLC)
      ELSE IF ( NOMPRO(1:2) .EQ. 'RE' ) THEN
C          ==>   RESOUDRE              ---------------------------------
         IF ( DETAIL ) WRITE (IMPRIM,  72)
 9007    CONTINUE
         WRITE (IMPRIM,  71)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:2) .EQ. 'CH' ) THEN
            IACDIR = 0
            CALL CHOLPW(M,M,IACDIR)
         ELSE IF ( NOMPRO(1:2) .EQ. 'CR' ) THEN
            CALL CROUPW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'FR' ) THEN
            CALL FRONTW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'GR' ) THEN
            CALL GRADIW(M,M)
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9007
      ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
C          ==>   CONTRAINTES           ---------------------------------
           CALL STRESW(M,M)
      ELSE IF ( NOMPRO(1:2) .EQ. 'FL' ) THEN
C          ==>   FLUX TEMPERATURES     ---------------------------------
           CALL FLUXTW(M)
      ELSE IF ( NOMPRO(1:2) .EQ. 'AS' ) THEN
C          ==>   ASSEMBLER             ---------------------------------
         IF ( DETAIL ) WRITE (IMPRIM,  92)
 9009    CONTINUE
         WRITE (IMPRIM,  91)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:2) .EQ. 'PR' ) THEN
            CALL ASSEMW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'MO' ) THEN
            CALL ASSGCW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'AT' ) THEN
            CALL ASSATW(M,M)
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9009
      ELSE IF ( NOMPRO(1:2) .EQ. 'IM' ) THEN
C        ==>   IMPRIMER                ---------------------------------
         CALL IMAGEW(M)
      ELSE IF ( NOMPRO(1:2) .EQ. 'TR' ) THEN
C        ==>   TRANSITOIRE             ---------------------------------
         CALL EVOLGW(M,M,TEMPS)
      ELSE IF ( NOMPRO(1:2) .EQ. 'PR' ) THEN
C        ==>   PROPRES                 ---------------------------------
         IF ( DETAIL ) WRITE (IMPRIM, 112)
 9011    CONTINUE
         WRITE (IMPRIM, 111)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:2) .EQ. 'CA' ) THEN
            CALL VALPRW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'VE' ) THEN
            CALL COBVVW(M,M)
         ELSE IF ( NOMPRO(1:2) .EQ. 'VA' ) THEN
            CALL CODEVW(M,M)
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9011
      ELSE IF ( NOMPRO(1:2) .EQ. 'UT' ) THEN
C        ==>   UTILITAIRES AUTRES      ---------------------------------
         IF ( DETAIL ) WRITE (IMPRIM, 132)
 9013    CONTINUE
         WRITE (IMPRIM, 131)
         CALL LIBMAJ(NOMPRO)
         IF ( NOMPRO(1:1) .EQ. 'P' ) THEN
            CALL PROIMW(M,LM)
         ELSE IF ( NOMPRO(1:1) .EQ. 'B' ) THEN
C           ==>   UTILITAIRES  ==>   B ---------------------------------
            IF ( DETAIL ) WRITE (IMPRIM,1132)
 9113       CONTINUE
            WRITE (IMPRIM,1131)
            CALL LIBMAJ(NOMPRO)
            IF ( NOMPRO(1:2) .EQ. 'UN' ) THEN
               CALL UNIONW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'MA' ) THEN
               CALL MAXDLW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'CH' ) THEN
               CALL BDISEW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
               CALL COSDBW(M,M,VALCLR,VALCLD)
            ELSE IF ( NOMPRO(1:2) .EQ. 'SY' ) THEN
               CALL SYMBNW(M,M)
            ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
               GO TO 9013
            ELSE
               WRITE (IMPRIM,5003)
            END IF
            GO TO 9113
         ELSE IF ( NOMPRO(1:2) .EQ. 'TA' ) THEN
C           ==>   UTILITAIRES   ==>   TAE ------------------------------
            IF ( DETAIL ) WRITE (IMPRIM,2132)
 9213       CONTINUE
            WRITE (IMPRIM,2131)
            CALL LIBMAJ(NOMPRO)
            IF ( NOMPRO(1:2) .EQ. 'SY' ) THEN
               CALL CSNTAW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'CH' ) THEN
               CALL CTYTAW(M,M)
            ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
               GO TO 9013
            ELSE
               WRITE (IMPRIM,5003)
            END IF
            GO TO 9213
         ELSE IF ( NOMPRO(1:2) .EQ. 'AU' ) THEN
C           ==>   UTILITAIRES   ==>   AUTRES   -------------------------
            IF ( DETAIL ) WRITE (IMPRIM,3132)
 9313       CONTINUE
            WRITE (IMPRIM,3131)
            CALL LIBMAJ(NOMPRO)
            IF ( NOMPRO(1:2) .EQ. 'CO' ) THEN
               CALL CORNOW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'DE' ) THEN
               CALL DEFINW(M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'EL' ) THEN
               CALL ELAPLW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'FO' ) THEN
               CALL FOINRW(M,M)
            ELSE IF ( NOMPRO(1:2) .EQ. 'TE' ) THEN
               CALL TESTSW(M,M,FFRONT,VALCLR,VALCLD)
            ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
               GO TO 9013
            ELSE
               WRITE (IMPRIM,5003)
            END IF
            GO TO 9313
         ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
            GO TO 1
         ELSE
            WRITE (IMPRIM,5003)
         END IF
         GO TO 9013
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
C          ==>   FINIR                 ---------------------------------
         STOP
      ELSE
         WRITE (IMPRIM,5003)
      END IF
      GO TO 1
      END
