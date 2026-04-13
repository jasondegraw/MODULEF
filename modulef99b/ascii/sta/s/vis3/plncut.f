      SUBROUTINE PLNCUT(M,A,OBS,PVU,IVERT,ALPHA,BETA,GEO2,GEO4,GEO5,
     + GEO6,NAFF,IOPTRA,LISTPO,EXIST,NEWCHA,IRET)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DEFINIR L'EQUATION DU PLAN DE COUPE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      OBS   : POSITION DE L'OBSERVATEUR
C      PVU   : POSITION DU POINT VU
C      IVERT : NUMERO DE L'AXE VERTICAL
C      ALPHA ; BETA : CONDITION D'OBSERVATION
C      NAFF  : TABLEAU DES ARETES VISIBLES ( DEFARV OPTION -2 )
C      IOPTRA: OPTIONS DE TRACE
C      LISTPO: LISTE DE POINTEUR DANS GEO4 DES FACES VISIBLES
C              ELLE EST CONSTRUITE PAR 'COCARF'
C      EXIST : .TRUE. SI LISTPO EST ORDONNEE SUIVANT LA DISTANCE
C      NEWCHA: = E ON INTRODUIT EXPLICITEMENT L'EQUATION
C              = P ON POINTE 3 POINTS SUR LA PEAU DE L'OBJET
C              = T ON DONNE LES COORDONNES DE TROIS POINTS
C  SORTIE :
C  ------
C      A(1:4) : EQUATION DU PLAN DE COUPE
C               A1*X + A2*Y + A3*Z + A4 = 0
C =====================================================================
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA SEPT-1987
C =====================================================================
C
      DIMENSION A(0:4),M(*)
      CHARACTER*1 NEWCHA
      LOGICAL EXIST,VUE,OK,LSHRNK,FACFRO,FACVIS,FACSUS,ALL,MIXT
      REAL MASQUE(4),MAT(4,4),MAT1(4,4),P2(4),PP2(4),PVU(3),OBS(3),
     +     GEO6(*),XX(3),YY(3),P(4),COORP(3,20),COOR3D(4),
     +     PP(3,3)
      INTEGER GEO2(*),NONO(20),NUAR(20),GEO5(*),GEO4(*),LISTPO(*),
     +NAFF(*),IOPTRA(*)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMCHA /BBID1(10),SHRINK,BBID2(4)
      COMMON/ COMLOG / BIDON(5),MIXT,LVIDE(13)
C
  102 FORMAT(' INDIQUEZ TROIS POINTS NON COLINEAIRES SUR LA PEAU DE',
     +' L''OBJET.')
  104 FORMAT(' DONNEZ LES 4 COEFFICIENTS  A , B , C , D  .',/,
     +' EQUATION DE LA FORME  : A*X + B*Y + C*Z + D = 0  :')
  106 FORMAT(' DONNER LES COORDONNEES DE TROIS POINTS NON COLINEAIRES',
     +' DANS L''ESPACE :' )
  108 FORMAT(' POINT NUMERO : ',I1,/,' X        Y         Z')
  110 FORMAT(' POINT ',I1,':   X=',G10.3,'   Y=',G10.3,'   Z=',G10.3 )
  111 FORMAT(' EQUATION DU PLAN :',/,
     +G10.3,'*X + ',G10.3,'*Y + ',G10.3,'*Z + ',G10.3 ,' = 0')
  109 FORMAT( ' %% ERREUR PLNCUT : POINT ',I1,' EXTERIEUR.' )
  120 FORMAT(' ** WARNING PLNCUT : CAS BIZZARD ! ')
  130 FORMAT(' >> RETOUR NIVEAU MENU >>' )
  140 FORMAT(' >> Q POUR QUITTER')
C
      IMPRIM = IINFO('I')
      NSUP = IINFO('GRAND')
      IRET = 0
      IOPT1 = ABS(IOPTRA(1))
      IOPT2 = ABS(IOPTRA(2))
      A(0) = 1
      ALL = MIXT
      IF ( IOPT1 .EQ. 8 ) ALL = .TRUE.
      IF ( (IOPT1.GE.4 .AND. IOPT1.LE.6 ) .AND. IOPT2.EQ.0 ) ALL=.TRUE.
      IF ( IOPT2.GE.10 .AND. IOPT2.LT.20 ) ALL = .TRUE.
C
      IF ( NEWCHA.EQ.'P' .OR. NEWCHA.EQ.'T' ) THEN
        IF ( NEWCHA .EQ. 'T' ) GOTO 300
C       --- INTRODUCTION DES TROIS POINTS VIA L'ECRAN
C           COORDONNEES DANS LE PLAN Z = -1
        LSHRNK = .FALSE.
        IF ( ( IOPT1.GE.4  .AND. IOPT1.LE.6 ) .OR. IOPT1.EQ.8 )
     +                                                 LSHRNK = .TRUE.
        IFEN = 5
        IF ( IELEG .EQ. 1 ) IFEN = 1
        IF ( ABS(ALPHA) .LE. .001 ) ALPHA = .2
        CALL FENTRI(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
        CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
        DXF = XMAF(IFEN) - XMIF(IFEN)
        DYF = YMAF(IFEN) - YMIF(IFEN)
        IF ( DXF .LE. DYF ) THEN
           BET = ATAN( ( DYF / DXF ) * TAN( ALPHA ) )
        ELSE
           BET = ALPHA
         ALPHA = ATAN( ( DXF / DYF ) * TAN( BET ) )
        END IF
        MASQUE(1) = - TAN( ALPHA )
        MASQUE(2) =   TAN( ALPHA )
        MASQUE(3) = - TAN( BET  )
        MASQUE(4) =   TAN( BET  )
        CALL MASQUI(MASQUE(1),MASQUE(2),MASQUE(3),MASQUE(4))
        CALL MASQU2(MASQUE(1),MASQUE(2),MASQUE(3),MASQUE(4))
        WRITE ( IMPRIM , 140 )
  200   WRITE ( IMPRIM , 102 )
        DO 20 I = 1 , 3
           CALL GETXYC(XX(I),YY(I),NEWCHA)
           IF ( NEWCHA .EQ. 'Q' ) THEN
              IRET = 1
              CALL BIP(2)
              WRITE(IMPRIM,130)
              RETURN
           ENDIF
   20   CONTINUE
        P(4) = 1.
        ZREF = -FLOAT(NSUP)
        NSUP = NSUP * .1
        VUE = .TRUE.
        IF ( IOPT1.EQ.3 .OR. IOPT1.EQ.6 ) THEN
           ZREF = 0.
           VUE = .FALSE.
        ENDIF
C       ---  CALCUL DE LA MATRICE DE CHANGEMENT DE REPERE :
        CALL MATUNI(MAT)
        CALL REPERR(OBS(1),OBS(2),OBS(3),PVU(1),PVU(2),PVU(3),IVERT
     +               ,MAT)
        CALL INVMAT(MAT,MAT1)
        DO 222 NI = 1 , 3
         X = XX(NI)
         Y = YY(NI)
         Z = ZREF
         OK = .FALSE.
C        --- PROJECTION SUR LA SURFACE
C        ---  METHODE :
C           1 - TEST DE TOUTES LES FACES FRONTIERES
C           2 - A CHAQUE FOIS QU'UNE FACE EST VISIBLE EXTRAIRE COORD.
C           3 - CHANGEMENT DE REPERE OBJET --> OBSERVATEUR
C           4 - PROJECTION DE LA FACETTE DANS LE PLAN Z=-1 (OBSERVATEUR)
C           5 - VERIFIER SI LE POINT VISE SE TROUVE A L'INTERIEUR
C           6 - SI 'NON' PASSER A LA FACETTE SUIVANTE
C           7 - SI 'OUI' COMPARER SA DISTANCE A L'OBS. A CELLE TROUVEE
C              POUR UN CALCUL ANTERIEUR : CONSEVER LA PLUS PROCHE
C              ( VALABLE SI IL EXISTE DES PARTIES CACHEES )
C           8 - CONTINUER AINSI POUR TOUTES LES FACETTES VISIBLES
C              QUAND LISTPO EST ORDONNE IL N'EST PAS NECESSAIRE
C              DE CONTINUER
C           9 - ...
C
         NBFF = GEO2(13)
C        === DETERMINER LE SENS DE PARCOURS DE LISTPO
         IF ( IOPT1.EQ.3 .OR. IOPT1.EQ.6 ) THEN
            IDEP = NBFF
            IARIV = 1
            IPAS = -1
         ELSE
            IDEP = 1
            IARIV = NBFF
            IPAS = 1
         ENDIF
         DO 1 I=IDEP,IARIV,IPAS
            IPE = LISTPO(I) - 1
            IF ( ALL ) GOTO 30
            CALL TSTFFV(IPE,GEO4,NAFF,FACFRO,FACVIS,FACSUS)
            IF (  FACVIS .EQV. VUE  ) THEN
               CONTINUE
            ELSE
               GOTO 1
            ENDIF
   30       CONTINUE
C           === FACETTE VISIBLE
C           === COORDONNEES ESPACE OBJET
            CALL COORPF(IPE,GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
            CALL COORPO (NNO,NONO,GEO6,COORP)
            IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C           === CHANGEMENT DE REPERE
            DO 3  K = 1 , NNO
               DO 2  J = 1 , 3
                  P(J) = COORP(J,K)
    2          CONTINUE
               CALL TRSFO1(P,MAT)
C              = REJET SI AU MOINS UN DES POINTS SE TROUVE DERIERE L'OBS
               IF ( P(3) .GE. 0 ) GOTO 1
C              === PROJECTION DANS LE PLAN ( X ET Y SEULEMENT )
               DO 4  J = 1 , 2
                  COORP(J,K) = P(J)/ABS(P(3))
    4          CONTINUE
C              === ON CONSERVE LA DISTANCE
               COORP(3,K) = P(3)
    3       CONTINUE
C           === (X,Y) SE TROUVE T-IL  A L'INTERIEUR DE L'ESPACE PROJETE
            CALL POSINT(X,Y,3,NCGF,COORP,ITEST)
            IF ( ITEST .EQ. 0 ) GOTO 1
C           === (X,Y) EST INTERIEUR A LA SURFACE
C           = CALCUL DE LA DISTANCE DU CENTRE DE GRAVITE A L'OBSERVATEUR
            CG = 0.
            DO 5  J = 1 , NNO
               CG = CG + COORP(3,J)
    5       CONTINUE
            CG = CG/FLOAT(NNO)
            IF ( (CG.GT.Z .AND. VUE) .OR. (CG.LT.Z .AND..NOT.VUE) ) THEN
C              === FACETTE PLUS PROCHE QUE LA PRECEDENTE CALCULEE OU
C                  DE LA DISTANCE DE REFERENCE
C              === LA FACETTE DE REFERENCE EST A -(INFINI) OU A 0
C                  SUIVANT L'OPTION
               Z = CG
               OK = .TRUE.
C              === CALCUL DES COORDONNEES DANS L'ESPACE TRIDIMENSIONNEL
               CALL COORSP(COORP,NNO,X,Y,NCGF,COOR3D,MAT1,ITEST)
C              === RECOPIE DES COORDONNEES DANS UNE VARIABLE LOCALE
               DO 15 KI = 1 , 3
                  PP(KI,NI) = COOR3D(KI)
   15          CONTINUE
               IF ( EXIST ) THEN
                  WRITE (IMPRIM,110) NI,COOR3D(1),COOR3D(2),COOR3D(3)
                  GOTO 222
               ENDIF
            ELSE IF ( CG .EQ. Z ) THEN
C              === CAS VICIEUX !
               CALL BIP(1)
               WRITE ( IMPRIM,120 )
            ENDIF
    1    CONTINUE
         IF ( .NOT. OK ) THEN
            CALL BIP(1)
            WRITE (IMPRIM,109) NI
            GOTO 200
         ELSE
            WRITE ( IMPRIM,110 ) NI,COOR3D(1),COOR3D(2),COOR3D(3)
        ENDIF
  222   CONTINUE
C       === LES TROIS POINTS SONT COMPLETEMENT DEFINIS
C       === DEFINITION DU PLAN DE COUPE
        GOTO 223
  300   CONTINUE
C       --- INTRODUCTION DES COORDONNEES DIRECTEMENT A CE NIVEAU SI
C            L'OPTION 'T' A ETE DEMANDEE.
        WRITE (IMPRIM,106)
        DO 301 ID = 1 , 3
           WRITE(IMPRIM,108) ID
           DO 302 JD = 1 , 3
              CALL LIBRSP( PP( JD , ID ) )
  302      CONTINUE
  301   CONTINUE
  223   CONTINUE
C       --- 1-ER POINT
        X1 = PP(1,1)
        Y1 = PP(2,1)
        Z1 = PP(3,1)
C       --- 2-EME POINT
        X2 = PP(1,2)
        Y2 = PP(2,2)
        Z2 = PP(3,2)
C       --- 3-EME POINT
        X3 = PP(1,3)
        Y3 = PP(2,3)
        Z3 = PP(3,3)
C       --- CALCUL DES COEFFICIENTS
        A(1) = (Y2-Y1)*(Z3-Z1) - (Z2-Z1)*(Y3-Y1)
        A(2) = (Z2-Z1)*(X3-X1) - (X2-X1)*(Z3-Z1)
        A(3) = (X2-X1)*(Y3-Y1) - (Y2-Y1)*(X3-X1)
        A(4) = -( A(1)*X1 + A(2)*Y1 + A(3)*Z1 )
        WRITE(IMPRIM,111) A(1),A(2),A(3),A(4)
       ELSE
C        --- INTRODUCTION EXPLICITE DE L'EQUATION DU PLAN
         WRITE ( IMPRIM , 104 )
         DO 12 I=1,4
            CALL LIBRSP( A(I) )
   12    CONTINUE
       ENDIF
       END
