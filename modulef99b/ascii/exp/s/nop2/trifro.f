      SUBROUTINE TRIFRO(M1,M2,XM1,XM2,COOR,IACOOR,NREFS,NREFA,
     +                  NPMAX,NBRNOE,IOPTIN,NPROPA,
     +                  NUMPIN,NBRINT,POIDS,NDSDE,MAXCHA,FRON,LFRO,
     +                  NFNOPE,NINOPE,NFBE,NIBE,NFNOPO,NINOPO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : GENERE UN MAILLAGE 2D PAR UNE METHODE DE TYPE FRONTAL.
C ---
C
C M1,XM1,M2,XM2 : LE(S) SUPER(S) TABLEAU(X) (EN GENERAL : M1=M2).
C COOR   : TABLEAU DES COORDONNEES DES POINTS FOURNIS.
C IACOOR : ADRESSE DE COOR DANS M1.
C NREFS  : TABLEAU DES REFERENCES DES POINTS DU CONTOUR.
C NREFA  : TABLEAU DES REFERENCES DES ARETES FRONTALIERES.
C NPMAX  : MAJORANT DU NOMBRE DE SOMMETS A GENERER.
C NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER.
C IOPTIN : OPTION DE RECHERCHE DE L'ARETE DE DEPART :
C            0 : PARMI TOUTES;  2 SI QUAD
C            1 : LA PREMIERE SE PRESENTANT (CF. CHXSEG); 3 SI QUAD
C NPROPA : COEFFICIENT DE PROPAGATION ET TYPE DE CELLE-CI.
C NBRINT : NOMBRE DE POINTS INTERNES FOURNIS.
C POIDS  : TABLEAU DES POIDS DES POINTS INTERNES FOURNIS.
C NDSDE  : NUMERO DU SOUS-DOMAINE. 
C  MAXCHA : MAJORANT DU NOMBRE DE SOMMETS STOCKES PAR SOMMETS 
C           DANS CHAINE
C  FRON   : DESCRIPTION DES ARETES DU CONTOUR
C  LFRON  : NOMBRE D"ARETES DU CONTOUR
C NFNOPE,NINOPE,NFBE,NIBE : NOPO ET B DE CONTROLE 
C NFNOPO : FICHIER DE LA S.D.S. NOPO.
C NINOPO : NIVEAU DE LA S.D.S. NOPO.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : P.L. GEORGE & E. SEVENO - INRIA 1992  (MODIFIE 1994)
C ......................................................................

      DIMENSION M1(*),M2(*),XM1(*),XM2(*)
      INTEGER NZNOPO(19),NZB(16),SAUVER
      INTEGER NONO(20),NOPO(20),NREF(26)
      REAL COORP(60)
      REAL COOR(2,NPMAX),POIDS(NPMAX)
      INTEGER NREFS(*),NREFA(*),NUMPIN(*)
      INTEGER ADAPTE,FRON(*)
      LOGICAL QUAD,SDTRI
  104 FORMAT(1X,78('&')/' MODULE TRIFRO : '/1X,78('&')/)                #F
  105 FORMAT(' S.D.S. NOPO               (NFNOPO ET NINOPO) : ',2I6/    #F
     +       ' NUMERO DE SOUS DOMAINE               (NDSDE) : ',I6)     #F
  106 FORMAT(1X,78('&')/' FIN DU MODULE TRIFRO '/1X,78('&')/)           #F

C 104 FORMAT(1X,78('&')/' MODULE TRIFRO : '/1X,78('&')/)                #GB
C 105 FORMAT(' O.D.S. NOPO              (NFNOPO AND NINOPO) : ',2I6/    #GB
C    +       ' NUMBER OF THE SUB-DOMAIN             (NDSDE) : ',I6)     #GB
C 106 FORMAT(1X,78('&')/' END OF MODULE TRIFRO '/1X,78('&')/)           #GB

      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C      
      QUAD  = .FALSE.
      IF ( IOPTIN .GE. 2 ) THEN 
         IOPTIN = IOPTIN - 2
         QUAD = .TRUE.
      END IF
      SDTRI = .TRUE.
      IF ( QUAD .AND. IMPRE .GE. 0 ) THEN
         SDTRI = .FALSE. 
      END IF
      NDIM  = 2
      NEMAX = 2 * NPMAX + 5
      ADAPTE = 0
      IF ( NFNOPE .GT. 0 ) ADAPTE = 1 
      IF (IMPRE .NE. 0) THEN
         WRITE (IMPRIM,104)
         IF (IMPRE .GE. 2) THEN
            WRITE (IMPRIM,105) NFNOPO,NINOPO,NDSDE  
            WRITE(IMPRIM,*) '(TRIFRO) : NPMAX = ',NPMAX
            IF ( ADAPTE .EQ. 1 ) THEN 
               WRITE(IMPRIM,*) '(TRIFRO) : AVEC CONTROLE'
            END IF
         END IF
      END IF
C
C     ---- ADRESSAGES DES TABLEAUX UTILES ------
C
      CALL READRE(1,':GEO',IAGEOM,3*NEMAX,M1,IRET)
      CALL READRE(2,':POI',IAPOID,NPMAX,M2,IRET)
      CALL READRE(1,':VOI',IAVOIS,3*NEMAX,M2,IRET)
C
C     ---- SAUVEGARDE DES COORDONNEES DES POINTS FRONTALIERS ------
C
      LSAUV  = 2 * NBRNOE + 2 * NBRINT
      CALL READRE(2,':SAV',IASAUV,LSAUV,M1,IRET)
      CALL TRTATA(COOR,XM1(IASAUV),LSAUV)
C
      CALL READRE(2,':RAY',IARAYO,NEMAX,M2,IRET)
      CALL READRE(2,':CEN',IACENT,2*NEMAX,M2,IRET)
      NBPF = NBRNOE
C
C     ---- POINTS INTERNES --------------------------
C
      IF (NBRINT .NE. 0) THEN
        DO 2 K = 1,NBRINT
          XM2(IAPOID+NBPF+K-1) = POIDS(K)
    2   CONTINUE
        CALL TUER(':WEI',M1)
      END IF
C                                                      
      NBPT = NBRNOE + NBRINT
      CALL READRE(1,':DET',IADETR,2*NEMAX,M1,IRET)
C
C                                                  MA , MB , NY  ----
C     ------------------------------------------
C     ------   PHASE 0 : CODAGE ITEMS IMPOSES  :
C     ------------------------------------------
C
C
C     ( DECALAGE DE 4 )
      DO 5 I=1,LFRO*2
         FRON(I) = FRON(I) + 4
 5    CONTINUE
      IF (LFRO .GT. 0 ) THEN
         NP2   = 2 * (NBPT-NBRINT+4)
         NAMAX = LFRO
         CALL READRE(1,'TCA2',IAAR2,    NP2,M1,IRET)
         CALL READRE(1,'TCAR',IAAR1,2*NAMAX,M1,IRET)
         CALL TRIH00(FRON,LFRO,NA,M1(IAAR1),M1(IAAR2),NP2)
         CALL READRE(1,'TCAR',IAAR1,  2*NA,M1,IRET)
      ELSE
         NP2=1
         NA = 1
         IAAR1=1
         IAAR2=1
      END IF
C
      LONG  = 3 * MAX(NEMAX,200)
      CALL READRE(1,':AAZ',IAMA,LONG,M1,IRET)
C     -----------------------------------------
C     ------   PHASE 1 : MAILLAGE DE LA BOITE :
C     -----------------------------------------
      NP     = NBPT
      NPDATA = NP 
      CALL TRIHE0(M1,M1,NEMAX,NPMAX,COOR,M1(IAGEOM),M2(IACENT),
     +            M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IADETR),NE,NP, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2))
C    -----------------------------------------------
C    ------   PHASE 2 : BOITE FRONTIERE FRONTALIER :
C    -----------------------------------------------  
      JOPTIN = 1 
      CALL READRE(1,':BRE',IBNFRO,2*NBRNOE,M1,IRET)
      DO 6 I=1,2*NBRNOE 
         M1(IBNFRO+I-1) = FRON(I)
    6 CONTINUE
      CALL TRIHE1(M1,M1,NEMAX,NPMAX,COOR,M1(IAGEOM),M2(IACENT),
     +            M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IASAUV),
     +            M1(IACOOR),JOPTIN,FRON,LFRO,NE,NP,NPDATA) 
C
      DO 7 I=1,2*NBRNOE 
         FRON(I) = M1(IBNFRO+I-1)
    7 CONTINUE
      CALL TUER(':BRE',M1)
C
      DO 8 I = 1,NE 
         IF (M1(IAGEOM+3*(I-1)) .EQ. 0) THEN
            CALL TASLO2(M1(IAGEOM),M2(IAVOIS),M2(IACENT),M2(IARAYO),
     +                  NE,I) 
         END IF
    8 CONTINUE 
C     --------------------------------------------------
C     ------   PHASE 3 : POIDS FRONTALIER ET POIDS SELON
C     ------   ADAPTATION OU CREATION GEOMETRIQUE PURE :
C     --------------------------------------------------  
      IF ( ADAPTE .EQ. 1 ) THEN  
C        ------      ADAPTATION :
         LSAUV  = 2 * NP
         CALL READRE(2,':SAW',IBSAUV,LSAUV,M1,IRET)
         CALL TRTATA(COOR,XM1(IBSAUV),LSAUV) 
C        SEUIL DE DECLENCHEMENT D'UNE REGULARISATION A LA FIN 
         SEUIL = 1.85
C        ------    RESTAURATION : 
CCCCCC         PRINT *,' SAUVER LE RECOLLEMENT      SI 1 '
CCCCCC         PRINT *,' SAUVER LE MAILLAGE EXTERNE SI 2 ' 
         SAUVER = 0
CCCCC         READ *,SAUVER 
C        
         IF ( IMPRE .GT. 2 ) THEN
            WRITE (IMPRIM,*) ' (TRIFRO) RESTAURATION NOPO CONTROLE ',
     +                        NFNOPE,NINOPE 
         END IF
         CALL SDREST(M1,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
         IA2E = M1(ICNOPE+8)
         IA4E = M1(ICNOPE+14)
         IA5E = M1(ICNOPE+17)
         NPC  = M1(IA2E+21)  
         NEC  = M1(IA2E+4) 
         NTRI = M1(IA2E+7) 
         NQUA = M1(IA2E+8) 
         IF ( IMPRE .GT. 2 ) THEN
            WRITE (IMPRIM,*) ' (TRIFRO) RESTAURATION B CONTROLE    ',
     +                        NFBE,NIBE 
         END IF
         CALL SDREST(M1,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
         IB2E = M1(ICBE+8)
         IB4E = M1(ICBE+14)
         ND   = M1(IB2E+8) 
         NPB  = M1(IB2E+9)
         IF ( ND .NE. 1 ) THEN 
            WRITE (IMPRIM,*) ' %% ERREUR TRIFRO: ND = ',ND, 
     +                       ' CAS NON TRAITE'
            STOP
         END IF 
         IF ( NPC .NE. NPB ) THEN 
            WRITE (IMPRIM,*) ' %% ERREUR TRIFRO: NOPO ET B ',
     +                       ' NON COMPATIBLES ',NPC,NPB
            STOP
         END IF 
C        ------   INTERIEUR ( FAIRE LA SIMP,VOIS ET LES H ): 
C        ------   1 : LES SIMP(1:3,1:*) :  PLUS BAS 
         NET = NTRI + 2 * NQUA + NE 
         IF ( NET .GT. NEMAX ) THEN
            WRITE (IMPRIM,*) ' %% ERREUR TRIFRO: NET = ',NET, 
     +                       ' POUR ',NEMAX,' ELEMENTS MAXIMUM'
            STOP
         END IF
         NPT = NPC  + NP 
         IF ( NPT .GT. NPMAX ) THEN
            WRITE (IMPRIM,*) ' %% ERREUR TRIFRO: NPT = ',NPT, 
     +                       ' POUR ',NPMAX,' POINTS MAXIMUM'
            STOP
         END IF
C        ------   2 : LES VOIS(1:3,1:*) :  PLUS BAS
C        ------   3 : LES H :  ICI 
         IF ( NFBE .GT. 0 ) THEN 
            READ (NFBE) LE,(XM1(IB4E+J-1),J=1,LE)
         END IF  
C
C        ------   RENORMALISATION : 
C            
         CALL ECHENB(M1(IA4E),NPC,M1(IB4E))
C
C        ------   EXTERIEUR ( FAIRE LA SIMP,VOIS ET LES H ): 
C        ------   1 : LES SIMP(1:3,1:*) :
         IEL = 0 
         DO 9 I=1,NE
            IF (M1(IAGEOM+3*(I-1)) .LT. 0) THEN 
               IEL = IEL + 1
               M1(IAGEOM + 3*(IEL-1))   = ABS(M1(IAGEOM + 3*(I-1))) 
               M1(IAGEOM + 3*(IEL-1)+1) = M1(IAGEOM + 3*(I-1)+1) 
               M1(IAGEOM + 3*(IEL-1)+2) = M1(IAGEOM + 3*(I-1)+2) 
            END IF
    9    CONTINUE
         NEF = IEL 
C        ------   2 : LES VOIS(1:3,1:*) :
         NSMAX  = 3 * NPMAX
         NHCOD  = NSMAX
         CALL READRE(1,':COD',IACOD,NHCOD,M2,IRET)
         CALL READRE(1,':ART',IAART,3*NE,M2,IRET)
         IF (IMPRE .GT. 2) THEN
           WRITE(IMPRIM,*)
           WRITE(IMPRIM,*) '(TRIFRO) : CONSTRUCTION DES VOISINS EXT'
         ENDIF
         CALL TABVOI(NEF,M1(IAGEOM),NHCOD,M2(IACOD),M2(IAART),
     +               M2(IAVOIS))  
         CALL TUER(':COD',M2)
         CALL TUER(':ART',M2)  
C         CALL CONTO2(NEF,M1(IAGEOM),M2(IAVOIS))
C        ------   3 : LES H :
         NPF = NP 
         CALL READRE(2,':POF',IAPOIF,NPF,M1,IRET) 
         DO 10 I=1,NPF 
            XM1(IAPOIF+I-1) = 0.
   10    CONTINUE
C        ------   INTERIEUR ( FAIRE LA SIMP,VOIS ET LES H ): 
C        ------   1 : LES SIMP(1:3,1:*) : 
         IA     = IA5E
         IAGEOC = IAGEOM + 3*NEF 
         IEL    = 0
         DO 11 I=1,NEC
            CALL CLNOPO(M1,M1,IA2E,IA4E,IA,NCGE,NDSDE,NNO,NONO,
     +                  NPO,NOPO,COORP,NREF)
            IF ( NCGE .EQ. 3 ) THEN
               IEL = IEL + 1 
               M1(IAGEOC+3*(IEL-1))   = NONO(1)
               M1(IAGEOC+3*(IEL-1)+1) = NONO(2)
               M1(IAGEOC+3*(IEL-1)+2) = NONO(3) 
            ELSE IF ( NCGE .EQ. 4 ) THEN
               IEL = IEL + 1 
               M1(IAGEOC+3*(IEL-1))   = NONO(1)
               M1(IAGEOC+3*(IEL-1)+1) = NONO(2)
               M1(IAGEOC+3*(IEL-1)+2) = NONO(3) 
               IEL = IEL + 1 
               M1(IAGEOC+3*(IEL-1))   = NONO(1)
               M1(IAGEOC+3*(IEL-1)+1) = NONO(3)
               M1(IAGEOC+3*(IEL-1)+2) = NONO(4) 
            ELSE
               WRITE (IMPRIM,*) ' ** WARNING TRIHER: NCGE = ',NCGE,I
            END IF
   11    CONTINUE
         NEC = IEL
C        ------   2 : LES VOIS(1:3,1:*) :  
         NSMAX  = 3 * NPMAX
         NHCOD  = NSMAX
         CALL READRE(1,':COD',IACOD,NHCOD,M2,IRET)
         CALL READRE(1,':ART',IAART,3*NEC,M2,IRET)
         IF (IMPRE .GT. 2) THEN
           WRITE(IMPRIM,*)
           WRITE(IMPRIM,*) '(TRIHER) : CONSTRUCTION DES VOISINS EXT'
         ENDIF 
         IAVOIC = IAVOIS + 3*NEF
         CALL TABVOI(NEC,M1(IAGEOC),NHCOD,M2(IACOD),M2(IAART),
     +               M2(IAVOIC))  
         CALL TUER(':COD',M2)
         CALL TUER(':ART',M2)  
C         CALL CONTO2(NEC,M1(IAGEOC),M2(IAVOIC))
C        ------   3 : LES H :  PLUS HAUT  ( DEJA FAIT ) 
C        ------------------------------------------------------------
C        ------   RECOLLEMENT (NON FRONTALIER + CONTROLE) :    ------ 
C        ------------------------------------------------------------
         IF ( IMPRE .GT. 2 ) THEN
            WRITE (IMPRIM,*) ' (TRIFRO) DEBUT RECOLLEMENT '
         END IF
         CALL RECOEI(M1,M1,NEMAX,NPMAX,
     +           NEF,NPF,M2(IACOOR),M1(IAGEOM),M2(IAVOIS),M1(IAPOIF),
     +           NEC,NPC,M1(IA4E)  ,M1(IAGEOC),M2(IAVOIC),M1(IB4E)  ,
     +           NE ,NP ,M2(IACOOR),M1(IAGEOM),M2(IAVOIS),M2(IAPOID), 
     +           IRET)
         CALL TUERSD(M1,'NOPO',NINOPE,1)
         CALL TUERSD(M1,'B   ',NIBE,1)  
         CALL TUER(':POF',M1)
         IF ( IRET .EQ. 1 ) STOP
C
C        ------   EN RETOUR :
C                      SIMP,       VOIS,       COOR,      POIDS
C          ALIAS M1(IAGEOM), M2(IAVOIS), M2(IACOOR), M2(IAPOID) 
C
C         CALL CONTO2(NE,M1(IAGEOM),M2(IAVOIS)) 
C
C        OUT : NP, NE, COOR, M2(IAVOIS), M1(IAGEOM) ET M2(IAPOID) POUR
C        ABREUVER TRIFR2 :
         NPP = NBRNOE + 4 + NBRINT
         CALL TUER(':AAZ',M1)  
C        ---------------------------------------------------------------
C        ENRICHIR OU DERAFFINER LA FRONTIERE : 
C        RECALCULER NBRNOE      ==> NBRNEW
C                   NFRO        ==> IANEWF
C                   COOR        ==> MIS A JOUR  
C                   NTACO       ==> MIS A JOUR  
C                   REFERENCES  ==> MISES A JOUR 
C        ---------------------------------------------------------------
         LGRO  =  MAX(NEMAX,200)/2
         CALL READRE(1,':BAZ',IANEWF,2*LGRO,M1,IRET) 
         CALL READRE(1,':NRS',IAREFS,LGRO,M1,IRET) 
         CALL READRE(1,':NRA',IAREFA,LGRO,M1,IRET) 
         CALL READRE(2,':SAX',ICSAUV,2*LGRO,M1,IRET)
         CALL READRE(2,':TAX',IDSAUV,2*NPP+10,M1,IRET)
         CALL READRE(2,':UAX',IHSAUV,NPP+5,M1,IRET)
         CALL READRE(1,':VAX',IAREST,NPP+5,M1,IRET)
         CALL READRE(1,':WAX',IAREAT,NPP+5,M1,IRET)
C        CALL TRIBOU(FRON,LFRO,NTACO,NCOMP,
         CALL TRIBOU(FRON,LFRO,
     +               M2(IAPOID),NREFS,NREFA,M1(IAREFS),M1(IAREFA),
     +               NPP,NBRNOE,NBRINT,M1(IASAUV),M1(IBSAUV),
     +               M1(ICSAUV),
     +               M1(IDSAUV),M1(IHSAUV),M1(IAREST),M1(IAREAT),
     +               M1(IANEWF),LGRO,NBRNEW,NPMAX) 
         CALL TUER(':VAX',M1)  
         CALL TUER(':WAX',M1)  
         CALL TUER(':TAX',M1)  
         CALL TUER(':UAX',M1)  
         CALL TUER(':SAW',M1)
         CALL READRE(1,':BAZ',IANEWF,2*NBRNEW,M1,IRET) 
         NPINIT = 12 + NBRNEW + NBRINT
         CALL READRE(2,':SAX',ICSAUV,2*NPINIT,M1,IRET)
         NBRMOE = NBRNEW
         IAFRO  = IANEWF 
         NPDATA = NBRNEW + NBRINT
         IF (NBRNEW .GT. 0 ) THEN
            NP2   = 2 * (NPDATA+4)
            NAMAX = NBRNEW
            CALL READRE(1,'TCA2',IAAR2,    NP2,M1,IRET)
            CALL READRE(1,'TCAR',IAAR1,2*NAMAX,M1,IRET)
            CALL TRIH00(M1(IANEWF),NPDATA-NBRINT,NA,M1(IAAR1),M1(IAAR2),
     $           NP2)

            CALL READRE(1,'TCAR',IAAR1,  2*NA,M1,IRET)
         ELSE
            NP2=1
            NA = 1
            IAAR1=1
            IAAR2=1
         END IF
      ELSE  
C        ------   MAILLAGE NATUREL : 
C        DECLENCHEMENT D'UNE REGULARISATION A LA FIN 
         SEUIL = 1.98
C     ------   POIDS FRONTALIER ET POINTS FIXES   ------
       CALL INIPO2(FRON,LFRO,NP,NBRINT,M1(IAMA),COOR,M2(IAPOID)) 
         CALL TUER(':AAZ',M1)  
         NBRMOE = NBRNOE 
      END IF
      CALL TUER(':RAY',M2)
      CALL TUER(':CEN',M2)
      CALL TUER(':DET',M1)
      CALL READRE(1,':VOI',IAVOIS,3*NE,M2,IRET)

C-----------------------------------------------------------------------
C     APPEL DE LA PROCEDURE DE L'ALGORITHME DU MAILLAGE 2D FRONTAL
C-----------------------------------------------------------------------
                    
C---- NOMBRE MAXIMAL DE SEGMENTS DU FRONT, DE CLES, DE CANDIDATS -------
      NSMAX  = 3 * NPMAX
      NCMAX  = NPMAX
      MAXCAN = 10000

C      CALL READRE(2,':GRI',IAGRI,2*NPMAX,M2,IRET)

      CALL READRE(1,':PTS',IAPTS,NPMAX,M2,IRET) 
      CALL READRE(1,':PCA',IAPCA,NPMAX,M2,IRET)
      CALL READRE(1,':PSU',IAPSU,NPMAX,M2,IRET) 

      CALL READRE(1,':SE1',IASE1,NSMAX,M2,IRET)
      CALL READRE(1,':SE2',IASE2,NSMAX,M2,IRET)
      CALL READRE(1,':SSU',IASSU,NSMAX,M2,IRET) 

      CALL READRE(1,':PIL',IAPIL,NCMAX,M2,IRET)
      CALL READRE(1,':PCL',IAPCL,NCMAX,M2,IRET)
      CALL READRE(1,':PIN',IAPIN,NCMAX,M2,IRET) 
      CALL READRE(1,':PFG',IAPFG,NCMAX,M2,IRET)
      CALL READRE(1,':PFD',IAPFD,NCMAX,M2,IRET)
      CALL READRE(1,':SCL',IASCL,NCMAX,M2,IRET)
      CALL READRE(1,':SIN',IASIN,NCMAX,M2,IRET)
      CALL READRE(1,':SFG',IASFG,NCMAX,M2,IRET)
      CALL READRE(1,':SFD',IASFD,NCMAX,M2,IRET) 

      CALL READRE(1,':NOC',IANOC,MAXCAN,M2,IRET)
      CALL READRE(2,':XYC',IAXYC,2*MAXCAN,M2,IRET) 
      CALL READRE(2,':DIS',IADIS,MAXCAN,M2,IRET)  
C
      IF (IMPRE .GT. 1) THEN
        WRITE(IMPRIM,*)
        WRITE(IMPRIM,*) '(TRIFRO) : TRIFR2 (MAILLAGE 2D PAR UNE',
     +          ' METHODE DE TYPE FRONTAL)'
      ENDIF 
      IF ( ADAPTE .EQ. 0 ) THEN
          LONGRI = 2 * NPMAX
          CALL READRE(2,':GRI',IAGRI,LONGRI,M2,IRET) 
          CALL TRIFR2(NBRMOE,NBRINT,NP,COOR,COOR,NP,NPROPA,IOPTIN,
     +         FRON,LFRO,NE,NEMAX,M1(IAGEOM),
     +         M2(IAVOIS),NPMAX,M2(IAPOID),M2(IAGRI),NPMAX,M2(IAPIL),
     +         NCMAX,M2(IAPCL),M2(IAPIN),M2(IAPFG),M2(IAPFD),
     +         NPMAX,M2(IAPTS),M2(IAPCA),M2(IAPSU),
     +         NCMAX,M2(IASCL),M2(IASIN),M2(IASFG),M2(IASFD),
     +         NSMAX,M2(IASE1),M2(IASE2),M2(IASSU),
     +         MAXCAN,M2(IANOC),M2(IAXYC),M2(IADIS))
      ELSE
          CALL MAXTAM(M2,IAMAX,LMAX) 
          LONGRI = ( LMAX - 1000 ) / 2  
          LONGRI = MIN(LONGRI,3*NPMAX)
          CALL READRE(2,':GRI',IAGRI,2*LONGRI,M2,IRET) 
          LGRO = NBRMOE
          CALL TRIFR2(NBRMOE,NBRINT,NP,COOR,M1(ICSAUV),NPINIT,
     +         NPROPA,IOPTIN,
     +         M1(IAFRO),LGRO,NE,NEMAX,M1(IAGEOM),
     +         M2(IAVOIS),NPMAX,M2(IAPOID),M2(IAGRI),LONGRI,M2(IAPIL),
     +         NCMAX,M2(IAPCL),M2(IAPIN),M2(IAPFG),M2(IAPFD),
     +         NPMAX,M2(IAPTS),M2(IAPCA),M2(IAPSU),
     +         NCMAX,M2(IASCL),M2(IASIN),M2(IASFG),M2(IASFD),
     +         NSMAX,M2(IASE1),M2(IASE2),M2(IASSU),
     +         MAXCAN,M2(IANOC),M2(IAXYC),M2(IADIS))
      END IF
      IF (IMPRE .GT. 1) THEN
        WRITE(IMPRIM,*) '(TRIFRO) : FIN TRIFR2 ',NP,NE
      ENDIF
       

      CALL TUER(':ARE',M1)
      CALL TUER(':POI',M2)
      CALL TUER(':GRI',M2)
      CALL TUER(':PIL',M2)
      CALL TUER(':PCL',M2)
      CALL TUER(':PIN',M2)
      CALL TUER(':PFG',M2)
      CALL TUER(':PFD',M2)
      CALL TUER(':PTS',M2)
      CALL TUER(':PCA',M2)
      CALL TUER(':PSU',M2)
      CALL TUER(':SCL',M2)
      CALL TUER(':SIN',M2)
      CALL TUER(':SFG',M2)
      CALL TUER(':SFD',M2)
      CALL TUER(':SE1',M2)
      CALL TUER(':SE2',M2)
      CALL TUER(':SSU',M2)
      CALL TUER(':NOC',M2)
      CALL TUER(':XYC',M2)
      CALL TUER(':DIS',M2)

C---- READRESSAGE DES TABLEAUX UTILES ----------------------------------

      CALL READRE(1,':GEO',IAGEOM,3*NE,M1,IRET)
      CALL READRE(1,':VOI',IAVOIS,3*NE,M2,IRET) 
          
C---- RECONSTRUCTION DU TABLEAU DES VOISINS ----------------------------
                                     
      NHCOD = NSMAX
      CALL READRE(1,':COD',IACOD,NHCOD,M2,IRET)
      CALL READRE(1,':ART',IAART,3*NE,M2,IRET)
      IF (IMPRE .GT. 1) THEN
        WRITE(IMPRIM,*)
        WRITE(IMPRIM,*) '(TRIFRO) : RECONSTRUCTION DES VOISINS',NE,NHCOD
      ENDIF
      CALL TABVOI(NE,M1(IAGEOM),NHCOD,M2(IACOD),M2(IAART),M2(IAVOIS))
      CALL TUER(':COD',M2)
      CALL TUER(':ART',M2)

C---- MESURE DE LA QUALITE DU MAILLAGE ET REGULARISATION EVENTUELLE ----
                  
      NPFIX = NBRMOE + NBRINT + 12
      CALL READRE(1,':NEW',IANEW,NPMAX,M2,IRET)
      IF ( .NOT. QUAD ) THEN
         IF (IMPRE .GT. 1) THEN
            WRITE(IMPRIM,*)
            WRITE(IMPRIM,*) '(TRIFRO) : MESURE DE LA QUALITE',
     +      ' DU MAILLAGE ET REGULARISATION EVENTUELLE'
         ENDIF
      CALL REGTRI(NE,NP,COOR,M1(IAGEOM),M2(IAVOIS),NPFIX,M2(IANEW),
     +            SEUIL) 
      END IF
      CALL TUER(':NEW',M2)
C
      IF ( .NOT. QUAD )  THEN
         CALL TUER(':VOI',M2) 
      END IF

C     ---------------------------------------
C     ------   PHASE 4 : REMISE A L'ECHELLE :
C     --------------------------------------- 
      IF ( QUAD ) THEN     
         IMPRES = IMPRE
         IMPRE  = 0
         CALL BAVARD(IMPRE) 
      END IF
      CALL TRIFR3(ADAPTE,
     +     COOR,M1(IAGEOM),M1(IASAUV),M1(IACOOR),NE,NP,NPDATA)
      IF ( QUAD ) THEN     
         IMPRE = IMPRES
         CALL BAVARD(IMPRE) 
      END IF
      CALL TUER(':SAV',M1)
      CALL TUER(':INF',M2)
      CALL TUER(':JNF',M1)   
C     ----------------------------
C     CONSTRUCTION DE LA S.D. NOPO
C     ----------------------------  
      IF ( SDTRI ) THEN
C     ---- DESCRIPTION DES ELEMENTS :
         IZ = 0
         CALL READRE(1,':DES',IADESC,5*NE,M2,IRET)
c         CALL READRE(1,':RFC',IAREFC,2*NCOMP,M1,IRET)
         DO 17 J = 1,NE
           IA1 = IADESC + 5 * J - 5
           M2(IA1)   = 3
           M2(IA1+1) = NDSDE
           M2(IA1+2) = ABS(M1(IAGEOM+3*(J-1)))
           M2(IA1+3) = ABS(M1(IAGEOM+3*(J-1)+1))
           M2(IA1+4) = ABS(M1(IAGEOM+3*(J-1)+2))
   17    CONTINUE  
      END IF
C
      IF ( .NOT. QUAD )  THEN
         CALL TUER(':GEO',M1) 
      END IF
C     ----   LES REFERENCES :
      IF ( SDTRI ) THEN
         LNOFA = 3 * NE
         CALL READRE(1,':REA',IANOFA,LNOFA,M1,IRET)
         CALL READRE(1,':RES',IANOFS,LNOFA,M1,IRET) 
C        --- DECALAGE = 0 ( MAILLAGE STANDARD ) 
         IDECAL = 0  
         IF ( ADAPTE .EQ. 0 ) THEN
            CALL TRIHE4(M2(IADESC),NE,
     +            M1(IANOFA),M1(IANOFS),LNOFA,NBRMOE,NBRINT,
     +            NREFS,NREFA,NUMPIN,IDECAL, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2)) 
         ELSE
            CALL TRIHE4(M2(IADESC),NE,
     +            M1(IANOFA),M1(IANOFS),LNOFA,NBRMOE,NBRINT,
     +            M1(IAREFS),M1(IAREFA),NUMPIN,IDECAL, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2)) 
            CALL TUER(':NRS',M1)
            CALL TUER(':NRA',M1)
         END IF 
C
         IMPRES = IMPRE
         IMPRE  = 0
         CALL BAVARD(IMPRE) 
         NIVEAU = NINOPO
         IF ( QUAD ) NIVEAU = NINOPO + 1
         CALL CONOPO(M1,M1,NDIM,NE,NP,IADESC,IANOFS,IANOFA,IZ,IACOOR,
     +               NFNOPO,NIVEAU)
         IMPRE = IMPRES
         CALL BAVARD(IMPRE) 
         CALL TUER(':REA',M1)
         CALL TUER(':RES',M1)
         CALL TUER(':RFC',M1)
         CALL TUER(':DES',M2)
         IF (IMPRE.NE.0) THEN
            WRITE (IMPRIM,106)
         ENDIF 
      END IF
      CALL TUER(':NTS',M1)
C
      IF ( .NOT. QUAD ) THEN 
         RETURN
      END IF 
C
C---- ON QUITTE ICI LA PARTIE TRIANGULATION POUR PASSER A LA -----------
C---- QUADRANGULATION --------------------------------------------------

C---- ADRESSAGE DU TABLEAU DESCRIPTIF DES ELEMENTS DE LA QUADRANGULATION

      CALL READRE(1,':QUA',IAQUAD,4*NE,M1,IRET)

C---- ADRESSAGE DU TABLEAU DES ARETES VOISINES DES TRIANGLES -----------

      CALL READRE(1,':AVO',IAAVOI,3*NE,M1,IRET)

C---- ADRESSAGE DU TABLEAU DE VISIBILITE DES ARETES D'UN TRIANGLE ------

      CALL READRE(1,':VSB',IAVSBA,NE,M1,IRET)

C---- ADRESSAGE DU TABLEAU DES MARQUES ---------------------------------

      CALL READRE(1,':MAR',IAMARQ,NE,M1,IRET)

C---- ADRESSAGE DU TABLEAU SERVANT DE PILE -----------------------------

      CALL READRE(1,':PIL',IAPILE,3*NE,M1,IRET)

C---- ADRESSAGE DE TABLEAUX AUXILIAIRES POUR L'ETAPE DE SUPPRESSION ----
C---- DE QUADRANGLES ---------------------------------------------------

      CALL READRE(1,':NOE',IANOEL,10*NPMAX,M1,IRET)
      CALL READRE(1,':ELS',IAELMS,NE,M1,IRET)
      CALL READRE(1,':NNO',IANNOU,NPMAX,M1,IRET)
      CALL READRE(1,':MPT',IAMPTS,NPMAX,M1,IRET)
      CALL READRE(1,':MEL',IAMELS,NE,M1,IRET)

C---- CONSTRUCTION DE LA QUADRANGULATION -------------------------------
      CALL QDRGLR(NBRMOE,NBRINT,NP,NPMAX,COOR,
     +            NE,M1(IAGEOM),M2(IAVOIS),M1(IAAVOI),
     +            NQUAD,M1(IAQUAD),M1(IAVSBA),M1(IANOEL),
     +            M1(IAMARQ),M1(IAPILE),
     +            M1(IAMPTS),M1(IAELMS),M1(IAMELS),M1(IANNOU)) 

      CALL READRE(1,':QUA',IAQUAD,4*NE,M1,IRET)
      CALL TUER(':VOI',M2)
      CALL TUER(':GEO',M1)
      CALL TUER(':AVO',M1)
      CALL TUER(':VSB',M1)
      CALL TUER(':MAR',M1)
      CALL TUER(':PIL',M1)
      CALL TUER(':NOE',M1)
      CALL TUER(':ELS',M1)
      CALL TUER(':NNO',M1)
      CALL TUER(':MPT',M1)
      CALL TUER(':MEL',M1)

C-----------------------------------------------------------------------
C     CONSTRUCTION DE LA S.D. NOPO
C-----------------------------------------------------------------------

C---- DESCRIPTION DES ELEMENTS -----------------------------------------

      IZ=0
      CALL READRE(1,':DES',IADESC,6*NE,M2,IRET)
c     CALL READRE(1,':RFC',IAREFC,2*NCOMP,M1,IRET)
      IA1=IADESC   
      DO 201 J = 1,NE
         IF (M1(IAQUAD+4*(J-1)+3).EQ.0) THEN
            NCGE = 3 
         ELSE
            NCGE = 4
         ENDIF
         M2(IA1)   = NCGE
         M2(IA1+1) = NDSDE
         M2(IA1+2) = ABS(M1(IAQUAD+4*(J-1)))
         M2(IA1+3) = ABS(M1(IAQUAD+4*(J-1)+1))
         M2(IA1+4) = ABS(M1(IAQUAD+4*(J-1)+2))
         IF (NCGE.EQ.4) THEN
            M2(IA1+5) = ABS(M1(IAQUAD+4*(J-1)+3))
            IA1 = IA1 + 6
         ELSE
            IA1 = IA1 + 5
         ENDIF
 201  CONTINUE
      CALL TUER(':QUA',M1)

C----

      LNOFA = 4 * NE
      CALL READRE(1,':REA',IANOFA,LNOFA,M1,IRET)
      CALL READRE(1,':RES',IANOFS,LNOFA,M1,IRET)
C     --- DECALAGE = 0 ( MAILLAGE STANDARD ) 
      IDECAL = 0  
      IF ( ADAPTE .EQ. 0 ) THEN
C         CALL TRIHE4(M2(IADESC),NE,NTACO,M1(IAREFC),NCOMP,
         CALL TRIHE4(M2(IADESC),NE,
     +            M1(IANOFA),M1(IANOFS),LNOFA,NBRMOE,NBRINT,
     +            NREFS,NREFA,NUMPIN,IDECAL, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2)) 
      ELSE
c         CALL TRIHE4(M2(IADESC),NE,NTACO,M1(IAREFC),NCOMP,
         CALL TRIHE4(M2(IADESC),NE,
     +            M1(IANOFA),M1(IANOFS),LNOFA,NBRMOE,NBRINT,
     +            M1(IAREFS),M1(IAREFA),NUMPIN,IDECAL, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2)) 
         CALL TUER(':NRS',M1)
         CALL TUER(':NRA',M1)
      END IF 
C
      IMPRES = IMPRE
      IMPRE = 0
      CALL BAVARD(IMPRE) 
      CALL CONOPO(M1,M1,NDIM,NE,NP,IADESC,IANOFS,IANOFA,IZ,IACOOR,
     +            0,NINOPO)
      CALL TUER(':REA',M1)
      CALL TUER(':RFC',M1)
      CALL TUER(':RES',M1)
      CALL TUER(':DES',M2)
C     
      NBITER = 3
      CALL REGMA2(M1,0,NINOPO,0,NINOPO,NBITER,NUMPIN,NBRINT)
      DO 203 I = 1,2 
         CALL SUNOCO(M1,M1,0,NINOPO,0,NINOPO) 
         IF ( I .EQ. 2 ) THEN
            IMPRE = IMPRES
            CALL BAVARD(IMPRE) 
         END IF
         CALL REGMA2(M1,0,NINOPO,0,NINOPO,1,NUMPIN,NBRINT)
 203  CONTINUE

CPP      CALL TUER(':PIN',M1)
      CALL TUER(':PIN',M2)

C---- SUPPRESSION DES TRIANGLES DE MAUVAISE QUALITE PAR SWAPPING
C---- AJUSTER EVENTUELLEMENT LE SEUIL DANS "LELSWA".

      CALL SWATRI(M1,M1,0,NINOPO,NFNOPO,NINOPO)

      IF (IMPRE .NE. 0 ) THEN
         WRITE (IMPRIM,106)
      ENDIF  
      END

