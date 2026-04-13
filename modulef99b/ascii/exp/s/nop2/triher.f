      SUBROUTINE TRIHER(M1,M2,XM1,XM2,COOR,IACOOR,NREFS,NREFA,
     +                  NPMAX,NBRNOE,IOPTIN,NPROPA,
     +                  NUMPIN,NBRINT,POIDS,NDSDE,MAXCHA,FRON,LFRO,
     +                  NFNOPE,NINOPE,NFBE,NIBE,NFNOPO,NINOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MAILLAGE PAR LA METHODE DE VORONOI   (MODIFIE 1994)
C  ---   CAS 2D , CONTOUR QUELCONQUE , DONNEES DU CONTOUR .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M1,XM1,M2,XM2 : LE(S) SUPER(S) TABLEAU(X) ( EN GENERAL M1 = M2 )
C  COOR   : LES COORDONNEES DES POINTS FOURNIS
C  IACOOR : L'ADRESSE DE COOR DANS M
C  NREFS  : LA REFERENCE DES POINTS DU CONTOUR
C  NREFA  : LA REFERENCE DES ARETES FRONTALIERES
C  NPMAX  : UN MAJORANT DU NOMBRE DE SOMMETS A GENERER
C  NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER
C  IOPTIN : OPTION DE CREATION OU DE FOURNITURE DES POINTS INTERNES
C  NPROPA : COEFFICIENT DE PROPAGATION ET TYPE DE CELLE-CI
C  NUMPIN : LES NUMEROS DES POINTS INTERNES FOURNIS
C  NBRINT : NOMBRE DE POINTS INTERNES FOURNIS
C  POIDS  : POIDS DES POINTS INTERNES FOURNIS
C  NDSDE  : NUMERO DU SOUS-DOMAINE   
C  MAXCHA : MAJORANT DU NOMBRE DE SOMMETS STOCKES PAR SOMMETS 
C           DANS CHAINE
C  FRON   : DESCRIPTION DES ARETES DU CONTOUR
C  LFRON  : NOMBRE D"ARETES DU CONTOUR
C  NFNOPE,NINOPE,NFBE,NIBE : NOPO ET B DE CONTROLE 
C  NF(NI)NOPO : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL GEORGE INRIA 1983
C .....................................................................
      COMMON /BOITEV/XMIN,XMAX,YMIN,YMAX,COEFI
      DIMENSION M1(*),M2(*),XM1(*),XM2(*),COOR(2,*),NREFS(*),NREFA(*),
     +          NUMPIN(*),POIDS(*) 
      INTEGER NZNOPO(19),NZB(16),FRON(*)
      INTEGER ADAPTE
      INTEGER NONO(20),NOPO(20),NREF(26) 
      REAL COEFI(2,2),COEFOL(2,2),COEF(2,2)
      REAL COORP(60) 
      REAL*8  DMAX,DBLOC,DIBLOC,DJBLOC
      INTEGER PRECIS,MAXCHA
      PARAMETER(PRECIS=2**24-1)
      PARAMETER (COEFDC=1.15)
  104 FORMAT(1X,78('&')/' MODULE TRIHER : '/1X,78('&')/)                #F
  105 FORMAT(' S.D.S. NOPO               (NFNOPO ET NINOPO) : ',2I6/    #F
     +       ' NUMERO DE SOUS DOMAINE               (NDSDE) : ',I6)     #F
  106 FORMAT(1X,78('&')/' FIN DU MODULE TRIHER '/1X,78('&')/)           #F
C 104 FORMAT(1X,78('&')/' MODULE TRIHER : '/1X,78('&')/)                #GB
C 105 FORMAT(' O.D.S. NOPO              (NFNOPO AND NINOPO) : ',2I6/    #GB
C    +       ' NUMBER OF THE SUB-DOMAIN             (NDSDE) : ',I6)     #GB
C 106 FORMAT(1X,78('&')/' END OF MODULE TRIHER '/1X,78('&')/)           #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      NEMAX = 2 * NPMAX + 5
      ADAPTE = 0
      IF ( NFNOPE .GT. 0 ) ADAPTE = 1 
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,104)
      IF ( IMPRE .GE. 2 ) THEN
          WRITE (IMPRIM,105) NFNOPO,NINOPO,NDSDE
          IF ( ADAPTE .EQ. 1 ) THEN 
            WRITE(IMPRIM,*) '(TRIHER) : AVEC CONTROLE'
          END IF 
      END IF
C   
C     ----   ADRESSAGES DES TABLEAUX UTILES   --------------------------
C                                                             NSIM  ----
      CALL READRE(1,':GEO',IAGEOM,3*NEMAX,M1,IRET)
C                                            POIDS , RAYON , CENTRE ----
      CALL READRE(2,':POI',IAPOID,NPMAX,M2,IRET)
      CALL READRE(2,':RAY',IARAYO,NEMAX,M2,IRET)
      CALL READRE(2,':CEN',IACENT,2*NEMAX,M2,IRET)
      NBPF = NBRNOE
C     --- LES POINTS INTERNES   ---
      IF ( NBRINT .NE. 0 ) THEN
         DO 2 K=1,NBRINT
            XM2(IAPOID + NBPF + K - 1 ) = POIDS(K)
    2   CONTINUE
         CALL TUER(':WEI',M1)
      END IF
C                                                   VOIS , DETRUI   ----
      CALL READRE(1,':VOI',IAVOIS,3*NEMAX,M2,IRET)
      NBPT = NBRNOE + NBRINT
      CALL READRE(1,':DET',IADETR,2*NEMAX,M1,IRET)
C                                                             NFRO  ----
C                                                  MA , MB , NY  ----
      LONG  = 3 * MAX(NEMAX,200)
      CALL READRE(1,':AAZ',IAMA,LONG,M1,IRET)
C
      NDIM = 2
C     ------   SAUVEGARDE DES COORDONNEES DES POINTS FRONTALIERS  ---
      LSAUV  = 2 * NBRNOE + 2 * NBRINT
      CALL READRE(2,':SAV',IASAUV,LSAUV,M1,IRET)
      CALL TRTATA(COOR,XM1(IASAUV),LSAUV)
      NP     = NBPT
C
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
         NP2   = 2 * (NP-NBRINT+4)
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
C     -----------------------------------------
C     ------   PHASE 1 : MAILLAGE DE LA BOITE :
C     -----------------------------------------
      NPDATA = NP
      CALL TRIHE0(M1,M1,NEMAX,NPMAX,COOR,M1(IAGEOM),M2(IACENT),
     +            M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IADETR),NE,NP, 
     +            NA,M1(IAAR1),NP2,M1(IAAR2))
      COEFOL(1,1) = COEFI(1,1)
      COEFOL(1,2) = COEFI(1,2)
      COEFOL(2,1) = COEFI(2,1)
      COEFOL(2,2) = COEFI(2,2)
C
      IF ( ADAPTE .EQ. 0 ) THEN
C       -----------------------------------------------
C       ------   PHASE 2 : BOITE FRONTIERE FRONTALIER :
C       -----------------------------------------------  
         CALL TRIHE1(M1,M1,NEMAX,NPMAX,COOR,M1(IAGEOM),M2(IACENT),
     +            M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IASAUV),
     +            M1(IACOOR),IOPTIN,FRON,LFRO,NE,NP,NPDATA)
C        
         IF ( IOPTIN .EQ. 2  .OR. IOPTIN .EQ. 3 ) GO TO 50
C        ------------------------------------
C        ------   PHASE 3 : POINTS INTERNES :
C        ------------------------------------
         CALL TRIHE2(NEMAX,NPMAX,COOR,M2(IAPOID),M1(IAGEOM),
     +            M2(IACENT),M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IADETR),
     +            IOPTIN,NPROPA,FRON,LFRO,NE,NP,NBRINT,
     +            NA,M1(IAAR1),NP2,M1(IAAR2))
         CALL TUER(':POI',M2)
         CALL TUER(':RAY',M2)
         CALL TUER(':CEN',M2)
         CALL TUER(':VOI',M2)
         CALL TUER(':DET',M1)
         CALL TUER(':ARE',M1)
         CALL TUER(':AAZ',M1) 
C
      ELSE 
C
         JOPTIN = 1 
         CALL READRE(1,':BRE',IBNFRO,2*NBRNOE,M1,IRET)
         DO 6 I=1,2*NBRNOE 
C            M1(IBNFRO+I-1) = M1(IANFRO+I-1) + 4
            M1(IBNFRO+I-1) = FRON(I)
    6    CONTINUE
         CALL TRIHE1(M1,M1,NEMAX,NPMAX,COOR,M1(IAGEOM),M2(IACENT),
     +            M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IASAUV),
     +            M1(IACOOR),JOPTIN,FRON,LFRO,NE,NP,NPDATA) 
         DO 7 I=1,2*NBRNOE 
C            M1(IANFRO+I-1) = M1(IBNFRO+I-1)
            FRON(I) = M1(IBNFRO+I-1) 
    7    CONTINUE
         CALL TUER(':BRE',M1)
         LSAUV  = 2 * NP
         CALL READRE(2,':SAW',IBSAUV,LSAUV,M1,IRET)
         CALL TRTATA(COOR,XM1(IBSAUV),LSAUV) 
C
         DO 8 I = 1,NE 
            IF (M1(IAGEOM+3*(I-1)) .EQ. 0) THEN
            CALL TASLO2(M1(IAGEOM),M2(IAVOIS),M2(IACENT),M2(IARAYO),
     +                  NE,I) 
            END IF
    8    CONTINUE 
C        -----------------------------------------------------------
C        -----------------------------------------------------------
C        ------   CREATION DU SUPPORT ( MAILLAGE EXTERIEUR + NOPO
C            CONTROLE ) POUR CONSTRUIRE L'ESPACE DE CONTROLE  ------
C        -----------------------------------------------------------
C
         IF ( IMPRE .GT. 2 ) THEN
            WRITE (IMPRIM,*) ' (TRIHER) RESTAURATION NOPO CONTROLE ',
     +                        NFNOPE,NINOPE 
         END IF
C        ------   NOPO INTERIEUR ( LIRE LA NOPO ET LA B ): 
         CALL SDREST(M1,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
         IA2E = M1(ICNOPE+8)
         IA4E = M1(ICNOPE+14)
         IA5E = M1(ICNOPE+17)
         NPC  = M1(IA2E+21)  
         NEC  = M1(IA2E+4) 
         NTRI = M1(IA2E+7) 
         NQUA = M1(IA2E+8) 
         IF ( IMPRE .GT. 2 ) THEN
            WRITE (IMPRIM,*) ' (TRIHER) RESTAURATION B CONTROLE    ',
     +                        NFBE,NIBE 
         END IF
         CALL SDREST(M1,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
         IB2E = M1(ICBE+8)
         IB4E = M1(ICBE+14)
         ND   = M1(IB2E+8) 
         NPB  = M1(IB2E+9)
         IF ( ND .NE. 1 ) THEN 
            WRITE (IMPRIM,*) ' %% ERREUR TRIHER: ND = ',ND, 
     +                       ' CAS NON TRAITE'
            STOP
         END IF 
         IF ( NPC .NE. NPB ) THEN 
            WRITE (IMPRIM,*) ' %% ERREUR TRIHER: NOPO ET B ',
     +                       ' NON COMPATIBLES ',NPC,NPB
            STOP
         END IF 
C        ------   INTERIEUR ( FAIRE LA SIMP,VOIS ET LES H ): 
C        ------   1 : LES SIMP(1:3,1:*) :  PLUS BAS 
         NET = NTRI + 2 * NQUA + NE 
         IF ( NET .GT. NEMAX ) THEN
            WRITE (IMPRIM,*) ' %% ERREUR TRIHER: NET = ',NET, 
     +                       ' POUR ',NEMAX,' ELEMENTS MAXIMUM'
            STOP
         END IF
         NPT = NPC  + NP 
         IF ( NPT .GT. NPMAX ) THEN
            WRITE (IMPRIM,*) ' %% ERREUR TRIHER: NPT = ',NPT, 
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
           WRITE(IMPRIM,*) '(TRIHER) : CONSTRUCTION DES VOISINS EXT'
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
            WRITE (IMPRIM,*) ' (TRIHER) DEBUT RECOLLEMENT '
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
         HMIN =  PRECIS
         DO 15 I=1,NP 
            HLOC            = XM2(IAPOID+I-1)
            IF ( HLOC .GT. 0.0001 ) THEN
               HMIN            = MIN(HMIN,HLOC) 
            END IF
   15    CONTINUE 
C
C        -------------------------------------
C        ---   POUR LE CONTROLE (CONCON)   --- 
C        -------------------------------------
         NPSAV = NP
         NESAV = NE 
C        LE + 2 POUR CONCON !!!
         CALL READRE(1,':SCO',ISCOOR,2*NP+2,M2,IRET) 
         CALL READRE(1,':SPO',ISPOID,NP,M2,IRET) 
         CALL READRE(1,':SGE',ISGEOM,3*NE,M2,IRET) 
         CALL READRE(1,':SVO',ISVOIS,3*NE,M2,IRET) 
         DO  160 I=1,2*NP 
             M2(ISCOOR+I-1) = M2(IACOOR+I-1)
  160    CONTINUE
         DO  161 I=1,NP 
             M2(ISPOID+I-1) = M2(IAPOID+I-1)
  161    CONTINUE
         DO  162 I=1,3*NE 
             M2(ISGEOM+I-1) = M1(IAGEOM+I-1)
             M2(ISVOIS+I-1) = M2(IAVOIS+I-1)
  162    CONTINUE
        
         NPP = NBRNOE + 4 + NBRINT
C        ---------------------------------------------------------------
C        ENRICHIR OU DERAFFINER LA FRONTIERE : 
C        RECALCULER NBRNOE      ==> NBRNEW
C                   NFRO        ==> IANEWF
C                   COOR        ==> MIS A JOUR  
C                   NTACO       ==> MIS A JOUR  
C                   REFERENCES  ==> MISES A JOUR 
C        ---------------------------------------------------------------
         LGRO  =  MAX(NEMAX,200)/2
         CALL READRE(1,':NRS',IAREFS,LGRO,M1,IRET) 
         CALL READRE(1,':NRA',IAREFA,LGRO,M1,IRET) 
         CALL READRE(2,':SAX',ICSAUV,2*LGRO,M1,IRET)
         CALL READRE(1,':BAZ',IANEWF,2*LGRO,M1,IRET) 
         CALL READRE(2,':TAX',IDSAUV,2*NPP+10,M1,IRET)
         CALL READRE(2,':UAX',IHSAUV,NPP+5,M1,IRET)
         CALL READRE(1,':VAX',IAREST,NPP+5,M1,IRET)
         CALL READRE(1,':WAX',IAREAT,NPP+5,M1,IRET)
CPP         CALL TRIBOU(FRON,LFRO,NTACO,NCOMP,
         CALL TRIBOU(FRON,LFRO,
     +               M2(IAPOID),NREFS,NREFA,M1(IAREFS),M1(IAREFA),
     +               NPP,NBRNOE,NBRINT,M1(IASAUV),M1(IBSAUV),
     +               M1(ICSAUV),M1(IDSAUV),M1(IHSAUV),M1(IAREST),
     +               M1(IAREAT),M1(IANEWF),LGRO,NBRNEW,NPMAX) 
         CALL TUER(':VAX',M1)  
         CALL TUER(':WAX',M1)  
         CALL TUER(':TAX',M1)  
         CALL TUER(':UAX',M1)  
         CALL READRE(1,':BAZ',IANEWF,2*NBRNEW,M1,IRET) 
         CALL READRE(1,':CAZ',IBNEWF,2*NBRNEW,M1,IRET) 
         NPINIT = 12 + NBRNEW + NBRINT
         CALL READRE(2,':SAX',ICSAUV,2*NPINIT,M1,IRET)
         NBRMOE = NBRNEW
CCCCC         IAFRO  = IANEWF 
         NPDATA = NBRNEW + NBRINT 
C        ------   REDEPART : 
         DO 17 I=1,NPDATA 
            XM1(ICSAUV + 2*I - 2 ) = XM1(ICSAUV + 2*(I+4) - 2 )
            XM1(ICSAUV + 2*I - 1 ) = XM1(ICSAUV + 2*(I+4) - 1 )
   17    CONTINUE 
         NP = NPDATA 
C
         CALL TUER('TCA2',M1)
         CALL TUER('TCAR',M1)
         DO 118 I=1,NBRNEW 
            M1(IBNEWF+2*I - 2 ) =  M1(IANEWF + 2 * I - 2 ) +4
            M1(IBNEWF+2*I - 1 ) =  M1(IANEWF + 2 * I - 1 ) +4
 118    CONTINUE 
         IF (NBRNEW .GT. 0 ) THEN
            NP2   = 2 * (NP+4)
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
C        ------   LA BOITE AVEC LE NOUVEAU CONTOUR :
         CALL TRIHE0(M1,M1,NEMAX,NPMAX,M1(ICSAUV),M1(IAGEOM),
     +               M2(IACENT),M2(IARAYO),M2(IAVOIS),M1(IAMA),
     +               M1(IADETR),NE,NP,NA,M1(IAAR1),NP2,M1(IAAR2))
         CALL READRE(1,':CAZ',IBNEWF,2*NBRNEW,M1,IRET) 
         DO 18 I=1,NBRNEW 
            M1(IBNEWF+2*I - 2 ) =  M1(IANEWF + 2 * I - 2 ) 
            M1(IBNEWF+2*I - 1 ) =  M1(IANEWF + 2 * I - 1 ) 
   18    CONTINUE 
         CALL TUER(':BAZ',M1) 
         IANEWF = IBNEWF
C        ------   LE MARQUAGE :
         CALL TRIHE1(M1,M1,NEMAX,NPMAX,M1(ICSAUV),M1(IAGEOM),
     +            M2(IACENT),M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IASAUV),
     +            M1(IACOOR),IOPTIN,M1(IANEWF),NBRNEW,NE,NP,NPDATA) 
C        ------   LES POINTS INTERNES :
         DO 19 I=1,NPINIT
            COOR(1,I) = XM1(ICSAUV + 2*I - 2 )
            COOR(2,I) = XM1(ICSAUV + 2*I - 1 )
   19    CONTINUE 
         CALL TUER(':SAX',M1)
         X0N = COOR(1,5)
         Y0N = COOR(2,5)
         X1N = X0N
         Y1N = Y0N
         DO 191 I=6,NPINIT - 8 
            X0N = MIN(X0N, COOR(1,I) )
            Y0N = MIN(Y0N, COOR(2,I) )
            X1N = MAX(X1N, COOR(1,I) )
            Y1N = MAX(Y1N, COOR(2,I) )
  191    CONTINUE 
         PRINT *,' XO YO X1 Y1 ',X0N,Y0N,X1N,Y1N
C        ------   POINTS INTERNE : 
C  TABLEAU DES ARETES :
         CALL READRE(1,':ARETES',IARETES,4*NEMAX,M1,IRET)
C        --------------------------------------------------------------
C        ------   CONSTRUIRE LE CONTROLE I.E. :                  ------
C        ------   REMPLIR WEIGHT ET DIMENSIONNER TETE            ------
C        ------   TABLEAUX PARALLELES.                           ------
C        -------------------------------------------------------------- 
         CALL MAXTAM(M2,IAMAX,LMAX) 
         LMAX = LMAX - MAXCHA * NPMAX - 100  
         LMAX = MIN(LMAX,6*NPMAX)
C        
         HMIN1  = HMIN 
         CRECIS = PRECIS
         X0N   = MAX( 0. , X0N - HMIN )
         X1N   = MIN( CRECIS , X1N + HMIN )
         Y0N   = MAX( 0. , Y0N - HMIN )
         Y1N   = MIN( CRECIS , Y1N + HMIN )
         DELTAX = X1N - X0N
         DELTAY = Y1N - Y0N  
         IBOUCL = 0
         PRINT *,' DELTAX, DELTAY ET HMIN ',DELTAX,DELTAY,HMIN  
   20    CONTINUE 
        
         IBLOC = DELTAX / HMIN
         JBLOC = DELTAY / HMIN
         PRINT *,' HMIN IBLOC ',HMIN,IBLOC,JBLOC,DELTAX,DELTAY  
         HMIN  = DELTAX / IBLOC
         IBLOC = DELTAX / HMIN 
         HMIN  = DELTAY / JBLOC
         JBLOC = DELTAY / HMIN
         PRINT *,' HMIN IBLOC ',IBLOC,JBLOC,IBOUCL 
         DIBLOC = DBLE(IBLOC)
         DJBLOC = DBLE(JBLOC) 
         DBLOC   = MAX(DIBLOC,DJBLOC) 
         DMAX   = DBLE(LMAX)
         IF ( 2*(DIBLOC+1)*(DJBLOC+1) + 3 * DBLOC .GT. DMAX ) THEN  
            HMIN  =  COEFDC * HMIN
            WRITE(*,*) ' ** WARNING TRIHER : PAS DE LA GRILLE GROSSI.'
            WRITE(*,*) '                   ',HMIN,LMAX,NPMAX,IBOUCL
            IBOUCL = IBOUCL + 1 
            GO TO 20
         END IF
         IF ( IBOUCL .GE. 12 ) THEN
            WRITE(*,*) ' ** WARNING TRIHER : LE PAS DE LA GRILLE '
            WRITE(*,*) ' A ETE GROSSI  ',HMIN,LMAX,NPMAX,IBOUCL
            WRITE(*,*) ' ** QUADTREE PREFERABLE'
            WRITE(*,*) ' NON PREVU, ON CONTINUE NEANMOINS !! '
         END IF
         CALL READRE(2,':WEI',IAWEIG,(IBLOC+1)*(JBLOC+1),M2,IRET)
         CALL READRE(1,':TET',IATETE,(IBLOC+1)*(JBLOC+1),M2,IRET)
         CALL READRE(1,':MAK',IAMARK,NEMAX,M2,IRET)
         CALL CONCON(X0N,Y0N,X1N,Y1N,M2(ISPOID),M2(ISCOOR),NPSAV,
     +        M2(IAWEIG),IBLOC,JBLOC,M2(ISGEOM),M2(ISVOIS),NESAV,
     +        M2(IAMARK),NEMAX)
         CALL TUER(':MAK',M2)        
         CALL TUER(':SCO',M2)        
         CALL TUER(':SPO',M2)        
         CALL TUER(':SGE',M2)        
         CALL TUER(':SVO',M2)        
C        ------
C        OUT : NP, NE, COOR, M2(IAVOIS), M1(IAGEOM) ET M2(IAPOID) POUR
C        ABREUVER TRIFR2 :
C  TABLEAUX D'ECHANTILLONAGE 
         MAXECHAN = MAX(IBLOC,JBLOC)
         CALL READRE(2,':ECHAN',IAECHAN,MAXECHAN*2,M2,IRET) 
         CALL READRE(2,':HECHAN',IAHECHAN,MAXECHAN,M2,IRET) 
         CALL READRE(1,':CHAINE',IACHAINE,NPMAX*MAXCHA,M2,IRET)  
         CALL TRIHEA(NEMAX,NPMAX,COOR,M2(IAPOID),M2(IAWEIG),
     +           M2(IATETE),IBLOC,JBLOC,M1(IAGEOM),
     +           M2(IACENT),M2(IARAYO),M2(IAVOIS),M1(IAMA),M1(IADETR),
     +           IOPTIN,NPROPA,M1(IARETES),NE,NP,NBRINT, 
     +           M1(IANEWF),NBRNEW,X0N,Y0N,X1N,Y1N,HMIN1,
     +           M2(IAECHAN),M2(IAHECHAN),MAXECHAN,M2(IACHAINE),MAXCHA,
     +           NA,M1(IAAR1),NP2,M1(IAAR2))
         CALL TUER(':CAZ',M1)        
         CALL TUER(':ARETES',M1)
         CALL TUER(':CHAINE',M2)
         CALL TUER(':ECHAN',M2)
         CALL TUER(':HECHAN',M2)
         CALL TUER(':POI',M2)
         CALL TUER(':RAY',M2)
         CALL TUER(':CEN',M2)
         CALL TUER(':VOI',M2)
         CALL TUER(':DET',M1)
         CALL TUER(':ARE',M1)
         CALL TUER(':AAZ',M1) 
         COEF(1,1) = COEFOL(1,1)*COEFI(1,1)
         COEF(2,1) = COEFI(1,1)*COEFOL(2,1)+COEFI(2,1)
         COEF(1,2) = COEFOL(1,2)*COEFI(1,2)
         COEF(2,2) = COEFI(1,2)*COEFOL(2,2)+COEFI(2,2)
         COEFI(1,1) = COEF(1,1)
         COEFI(1,2) = COEF(1,2)
         COEFI(2,1) = COEF(2,1)
         COEFI(2,2) = COEF(2,2)

      END IF
C     ---------------------------------------
C     ------   PHASE 4 : REMISE A L'ECHELLE :
C     ---------------------------------------
      CALL TRIFR3(ADAPTE,
     +     COOR,M1(IAGEOM),M1(IASAUV),M1(IACOOR),NE,NP,NPDATA)
C
   50 CONTINUE
      CALL TUER(':SAV',M1)
      CALL TUER(':INF',M2)
      CALL TUER(':JNF',M1)
C     ------------------------------------
C     ------   PHASE 5 : CONSTRUIRE NOPO :
C     ------------------------------------
C                                                          GEOM  ----
      CALL READRE(1,':GEO',IAGEOM,3*NE,M1,IRET)
      IZ   = 0
C                                                          DESC  ----
      CALL READRE(1,':DES',IADESC,5*NE,M2,IRET)
C                                                          REFC  ----
CPP      CALL READRE(1,':RFC',IAREFC,2*NCOMP,M1,IRET)
C
      DO 27 J=1,NE
         IA1 = IADESC + 5*J - 5
         M2( IA1     ) = 3
         M2( IA1 + 1 ) = NDSDE
         M2( IA1 + 2 ) = M1( IAGEOM + 3 * ( J - 1 )    )
         M2( IA1 + 3 ) = M1( IAGEOM + 3 * ( J - 1 ) + 1 )
         M2( IA1 + 4 ) = M1( IAGEOM + 3 * ( J - 1 ) + 2 )
   27 CONTINUE
      CALL TUER(':GEO',M1)
C                                                         NOFA  -----
      LNOFA   = 3 * NE
      CALL READRE(1,':REA',IANOFA,LNOFA,M1,IRET)
C                                                         NOFS  -----
      CALL READRE(1,':RES',IANOFS,LNOFA,M1,IRET)
C
      IDECAL = 0  
      IF ( ADAPTE .EQ. 0 ) THEN
         CALL TRIHE4(M2(IADESC),NE,
     +            M1(IANOFA),M1(IANOFS),LNOFA,NBRNOE,NBRINT,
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
      CALL TUER('TCA2',M1) 
      CALL TUER('TCAR',M1) 
C
      IMPRES = IMPRE
      IMPRE = 0
      CALL BAVARD(IMPRE)
      CALL CONOPO(M1,M1,NDIM,NE,NP,IADESC,IANOFS,IANOFA,IZ,IACOOR,
     +            NFNOPO,NINOPO)
      IMPRE = IMPRES
      CALL BAVARD(IMPRE)
      CALL TUER(':NTS',M1)
      CALL TUER(':REA',M1)
      CALL TUER(':RFC',M1)
      CALL TUER(':RES',M1)
      CALL TUER(':DES',M2)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,106)
      END
