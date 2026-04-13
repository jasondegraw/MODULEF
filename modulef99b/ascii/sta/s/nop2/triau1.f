       SUBROUTINE TRIAU1(NPRE,NSUIV,ANGV,ANGI,DIST,COORD,NOFS,NOFA,
     +                   NTRMAX,NSMAX,NSD,NDSDE,COMPR,NEF,IMPRE,LIST,
     +                   NO5S)
C  ....................................................................
C    CE S.P. EST APPELLE PAR TRIGEO   VERSION JUIN 83
C  ....................................................................
      LOGICAL COMPR
      DOUBLE PRECISION PI,DPI
      DIMENSION NO5S(14,*),COORD(2,*),NPRE(*),NSUIV(*),NOFS(*),
     +          ANGV(*),ANGI(*),DIST(*),NOFA(*),NUSOM(10),LIST(*),
     +          NREFS(6),NREFA(6)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      EQUIVALENCE (NC,NS1)
      DATA PI,DPI/3.1415926535897932,6.2831853071795864/
      DATA A1/1.5/,A2/3.0/,AINT/2.0/,AINF/0.6/
  100 FORMAT(' %% ERREUR TRIGEO : TRIANGULATION ABANDONNEE',/,
     +' LE NOMBRE DE SOMMETS GENERES DEPASSE NSMAX :',I6)
  200 FORMAT(' %% ERREUR TRIGEO : TRIANGULATION ABANDONNEE',/
     +' LE NOMBRE DE TRIANGLES GENERES DEPASSE NTRMAX :',I6)
  300 FORMAT(' %% ERREUR TRIGEO : NOMBRE DE SOMMETS DE DEPART =',I6)
  400 FORMAT(' %% ERREUR TRIGEO : TRIANGULATION A VERIFIER ')
C
C    1 OU 2 OU PLUS DE TRIANGLES ?
C    -----------------------------
      NEF  = 0
      NDSR = 0
      LDEC = 0
      IF ( NSD .GT. 4 ) GO TO 10
      IZ = 0
      NCTOT = NSD
      NUSOM(1) = 3
      NUSOM(2) = NDSDE
      IF ( NSD-3 ) 1,2,3
    1 WRITE (IMPRIM,300) NSD
      STOP
C
C    3 SOMMETS DE DEPART
C    -------------------
    2 CONTINUE
      NUSOM(3) = 1
      NUSOM(4) = 2
      NUSOM(5) = 3
      NE       = 1
      NTRI     = 0
      CALL CONOP5(NO5S,NE,NUSOM,NOFS(1),NOFA(1),DIST,L5S,NDSR,NDSD,
     +            IZ,IZ,NTRI,IZ,IZ,IZ,IZ,IZ,NEF)
      GO TO 44
C
C    4 SOMMETS DE DEPART
C    -------------------
    3 CONTINUE
      NE   = 2
      NTRI = 0
      X = ( COORD(1,1)-COORD(1,3) )**2 + ( COORD(2,1)-COORD(2,3) )**2
      X1= ( COORD(1,2)-COORD(1,4) )**2 + ( COORD(2,2)-COORD(2,4) )**2
      IF ( X-X1 ) 4,6,6
C
C    DECOUPAGE EN TRIANGLES 1 2 3 ET 3 4 1
C    -------------------------------------
    4 CONTINUE
      NUSOM(3) = 1
      NUSOM(4) = 2
      NUSOM(5) = 3
      NUSOM(6) = NUSOM(1)
      NUSOM(7) = NUSOM(2)
      NUSOM(8) = 3
      NUSOM(9) = 4
      NUSOM(10)= 1
C    REMPLIR NREFS ET NREFA A PARTIR DE NOFS ET NOFA  ----
      DO  5 J=1,3
          NREFS(J)   = NOFS( J )
          NREFS(J+3) = NOFS( NUSOM(J+7) )
          NREFA(J)   = NOFA( J )
          NREFA(J+3) = NOFA( NUSOM(J+7) )
    5 CONTINUE
      NREFA(3) = 0
      NREFA(6) = 0
      CALL CONOP5(NO5S,NE,NUSOM,NREFS(1),NREFA(1),DIST,L5S,NDSR,NDSD,
     +            IZ,IZ,NTRI,IZ,IZ,IZ,IZ,IZ,NEF)
      NMAE = NO5S(2,1)
      LDEC = 7 - NMAE
      GO TO 44
C
C    DECOUPAGE EN TRIANGLES 1 2 4 ET 2 3 4
C    -------------------------------------
    6 CONTINUE
      NUSOM(3) = 1
      NUSOM(4) = 2
      NUSOM(5) = 4
      NUSOM(6) = NUSOM(1)
      NUSOM(7) = NUSOM(2)
      NUSOM(8) = 2
      NUSOM(9) = 3
      NUSOM(10)= 4
C    REMPLIR NREFS ET NREFA A PARTIR DE NOFS ET NOFA  ----
      DO  7 J=1,3
          NREFS(J)   = NOFS( NUSOM(J+2) )
          NREFS(J+3) = NOFS( NUSOM(J+7) )
          NREFA(J)   = NOFA( NUSOM(J+2) )
          NREFA(J+3) = NOFA( NUSOM(J+7) )
    7 CONTINUE
      NREFA(2) = 0
      NREFA(6) = 0
      CALL CONOP5(NO5S,NE,NUSOM,NREFS(1),NREFA(1),DIST,L5S,NDSR,NDSD,
     +            IZ,IZ,NTRI,IZ,IZ,IZ,IZ,IZ,NEF)
      NMAE = NO5S(2,1)
      LDEC = 7 - NMAE
      GO TO 44
C                     -------------------------------
C                     -----     CAS GENERAL     -----
C                     -------------------------------
   10 CONTINUE
      XX1 = COORD(1,1)
      XX2 = XX1
      YY1 = COORD(2,1)
      YY2 = YY1
      PIST   = PI / 3.
      DPIST  = 2. * PIST
      AMAX   = DPI - 0.6
C  -------------------------------------------------------------------
C    ON FORME LES TABLEAUX NPRE,NSUIV,DIST,ANGV,ANGI QUI DECRIVENT
C    LA FRONTIERE INITIALE
C  --------------------------------------------------------------------
      NDF = NSD
      DO 11 I=1,NDF
         NPRE(I)  = I - 1
         NSUIV(I) = I + 1
         XX1  = MIN( XX1,COORD(1,I) )
         XX2  = MAX( XX2,COORD(1,I) )
         YY1  = MIN( YY1,COORD(2,I) )
         YY2  = MAX( YY2,COORD(2,I) )
   11 CONTINUE
      NPRE(1)    = NDF
      NSUIV(NDF) = 1
C  --------------------------------------------------------------------
C    ON CALCULE LA LONGUEUR DES VECTEURS ASSOCIES AUX SOMMETS DE LA
C    FRONTIERE  ET L'ANGLE ENTRE CES VECTEURS ET L'AXE X
C  --------------------------------------------------------------------
      CALL PENTE5(NDF,1,COORD,DIST,ANGV)
      DO 12 I=2,NDF
         CALL PENTE5(I-1,I,COORD,DIST,ANGV)
   12 CONTINUE
C    ON CALCULE LES ANGLES INTERIEURS
      CALL ANGLE5(NDF,1,ANGV,ANGI)
      DO 13 I=2,NDF
         CALL ANGLE5(I-1,I,ANGV,ANGI)
   13 CONTINUE
C
C    NCTOT  : NOMBRE DE SOMMETS ACTUELS
C    NTRI   : NOMBRE DE TRIANGLES A UN MOMENT DONNE
C
      NCTOT = NDF
      NTRI  = 1
      NC    = 1
C  %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C   LA TRIANGULATION EST ABANDONNEE SI  NTRI>=NTRMAX  OU NS>=NSMAX
C  %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
   14 IF ( NTRI  .GE. NTRMAX ) GO TO 46
      IF ( NCTOT .GE. NSMAX  ) GO TO 47
C  *********************************************************************
C    RECHERCHE DE LA METHODE
C  *********************************************************************
      NCT  = NC
      TEST = 1.E10
      NCP  = NPRE(NC)
C
      DO 17 III=1,NDF
         I = III
C  ---------------------------------------------------------------------
C       SI L'ANGLE >=PI, ON CONTINUE LA RECHERCHE
C  ---------------------------------------------------------------------
         IF ( ANGI(NC) .GT. A2 ) GO TO 16
C  ---------------------------------------------------------------------
C       SI L'ANGLE < 2*PI/3, ON VA CHERCHER L'ANGLE LE PLUS PETIT
C  ---------------------------------------------------------------------
         IF ( ANGI(NC) .LT. AINT ) GO TO 21
C  --------------------------------------------------------------------
C       SI L'ANGLE >= 2*PI/3, ON RECHERCHE LE PLUS PETIT COTE
C  --------------------------------------------------------------------
         IF ( DIST(NCP) .GT. TEST ) GO TO 15
         TEST  = DIST(NCP)
         NCT   = NC
   15    IF ( DIST(NC) .GE. TEST ) GO TO 16
         TEST  = DIST(NC)
         NCT   = NC
   16    NCP   = NC
   17 NC = NSUIV(NC)
C  ---------------------------------------------------------------------
C    SI L'ANGLE <PI, ON VA FORMER UN TRIANGLE PAR LA 2-EME METHODE
C  ---------------------------------------------------------------------
      IF ( ANGI(NCT) .LE. A2 ) GO TO  18
C  *********************************************************************
C    TRIANGULATION TROISIEME METHODE
C  *********************************************************************
C    L'ANGLE >= PI. ON FORME UN TRIANGLE EQUILATERAL (NCT,NC,NCTOT)
C
      NC    = NSUIV(NCT)
      NCTOT = NCTOT + 1
      TETA  = ANGV(NCT) + PIST
      IF ( TETA .GE. DPI ) TETA = TETA - DPI
      COORD(1,NCTOT) = COORD(1,NCT) + COS(TETA) * DIST(NCT)
      COORD(2,NCTOT) = COORD(2,NCT) + SIN(TETA) * DIST(NCT)
      CALL TESTI1(XX1,XX2,YY1,YY2,COORD(1,NCTOT),COORD(2,NCTOT),
     +            NTRI ,NO5S,COORD,NRETOU)
      IF ( NRETOU .EQ. 1 ) GO TO 241
      DIST(NCTOT)  = DIST(NCT)
      ANGI(NCT)    = ANGI(NCT) - PIST
      ANGI(NC)     = ANGI(NC) - PIST
      ANGI(NCTOT)  = DPI - PIST
      ANGV(NCTOT)  = ANGV(NCT) - DPIST
      IF ( ANGV(NCTOT) .LT. 0. ) ANGV(NCTOT) = ANGV(NCTOT) - DPI
      ANGV(NCT) = TETA
      NO5S(5,NTRI ) = NCT
      NO5S(6,NTRI ) = NC
      NO5S(7,NTRI ) = NCTOT
      NTRI      = NTRI  + 1
      NDF       = NDF + 1
      NSUIV(NCT)   = NCTOT
      NSUIV(NCTOT) = NC
      NPRE(NC)     = NCTOT
      NPRE(NCTOT)  = NCT
C    ON CONTINUE LA TRIANGULATION
      GO TO 14
C  ********************************************************************
C    TRIANGULATION DEUXIEME METHODE
C  ********************************************************************
C    ON GENERE UN NOUVEAU SOMMET NCTOT SUR LA BISSECTRICE
C    DE L'ANGLE ANGI(NCT), ON FORME 2 TRIANGLES  (NP1,NCT,NCTOT),
C    (NCTOT,NCT,NS1). SI LE TEST DE VALIDITE DE CETTE METHODE N'EST PA
C    SATISFAIT ,ON RESTAURE LA FRONTIERE ANTERIEURE ET ON FORME
C    UN TRIANGLE PAR LA 1-ERE METHODE.
C
   18 NP1 = NPRE(NCT)
      NS1 = NSUIV(NCT)
      NP2 = NPRE(NP1)
      TETA = ANGV(NCT) + ANGI(NCT) / 2.
      IF ( TETA .GE. DPI ) TETA = TETA - DPI
      NCTOT = NCTOT + 1
      XL = ( 2. * ( DIST(NP1)+DIST(NCT) ) + DIST(NP2) + DIST(NS1) ) / 6.
      COORD(1,NCTOT) = COORD(1,NCT) + COS(TETA) * XL
      COORD(2,NCTOT) = COORD(2,NCT) + SIN(TETA) * XL
      CALL PENTE5(NCTOT,NS1,COORD,DIST,ANGV)
      CALL ANGLE5(NCTOT ,NS1,ANGV,ANGI)
      IF ( ANGI(NS1) .LT. AINF  .OR.  ANGI(NS1) .GT. AMAX ) GO TO 20
      CALL PENTE5(NP1,NCTOT,COORD,DIST,ANGV)
      CALL ANGLE5(NP2,NP1,ANGV,ANGI)
      IF ( ANGI(NP1) .LT. AINF  .OR.  ANGI(NP1) .GT. AMAX ) GO TO 19
      CALL ANGLE5(NP1,NCTOT,ANGV,ANGI)
      CALL TESTI1(XX1,XX2,YY1,YY2,COORD(1,NCTOT),COORD(2,NCTOT),NTRI ,
     +            NO5S,COORD,NRETOU)
      IF ( NRETOU .EQ. 1 ) GO TO 241
      NO5S(5,NTRI ) = NP1
      NO5S(6,NTRI ) = NCT
      NO5S(7,NTRI ) = NCTOT
      NTRI     = NTRI  + 1
      NO5S(5,NTRI ) = NCTOT
      NO5S(6,NTRI ) = NCT
      NO5S(7,NTRI ) = NS1
      NTRI     = NTRI  + 1
C    FORMATION DE LA NOUVELLE FRONTIERE
      NSUIV(NCTOT) = NS1
      NPRE(NCTOT)  = NP1
      NSUIV(NP1)   = NCTOT
      NPRE(NS1)    = NCTOT
C    ON CONTINUE LA TRIANGULATION
      GO TO 14
C  --------------------------------------------------------------------
C    RESTAURATION DE LA FRONTIERE ANTERIEURE
C    DANS LE CAS OU LES NOUVEAUX ANGLES DE LA FRONTIERE OBTENUE
C    APRES LA FORMATION DE 2 NOUVEAUX TRIANGLES
C    SONT TROP PETITS(< 0.6) OU TROP GRANDS ( > 2*PI-0.6)
C  --------------------------------------------------------------------
   19 CALL PENTE5(NP1,NCT,COORD,DIST,ANGV)
      CALL ANGLE5(NP2,NP1,ANGV,ANGI)
   20 CALL ANGLE5(NCT,NS1,ANGV,ANGI)
      NCTOT = NCTOT - 1
C  --------------------------------------------------------------------
C    ON VA FORMER UN TRIANGLE PAR LA 1-ERE METHODE
C  --------------------------------------------------------------------
      GO TO 23
C  --------------------------------------------------------------------
C    RECHERCHE DE L'ANGLE LE PLUS PETIT
C  --------------------------------------------------------------------
   21 TESTA = ANGI(NC)
      I     = I + 1
      NCT   = NC
      DO 22 J=I,NDF
         IF ( ANGI(NC) .GE. TESTA ) GO TO 22
         TESTA = ANGI(NC)
         NCT   = NC
   22 NC = NSUIV(NC)
C  --------------------------------------------------------------------
C    SI L'ANGLE > PI/2, ON VA UTILISER LA 2-EME METHODE
C  --------------------------------------------------------------------
      IF ( TESTA .GT. A1 ) GO TO 18
C  *********************************************************************
C    TRIANGULATION PAR LA PREMIERE METHODE
C  *********************************************************************
C    SI L'ANGLE <= PI/2, ON 'COUPE' UN TRIANGLE (NP1,NCT,NS1)
C  ---------------------------------------------------------------------
   23 NS1 = NSUIV(NCT)
      NP1 = NPRE(NCT)
      NP2 = NPRE(NP1)
      CALL PENTE5(NP1,NS1,COORD,DIST,ANGV)
      CALL ANGLE5(NP2,NP1,ANGV,ANGI)
      CALL ANGLE5(NP1,NS1,ANGV,ANGI)
      NO5S(5,NTRI ) = NP1
      NO5S(6,NTRI ) = NCT
      NO5S(7,NTRI ) = NS1
      NTRI     = NTRI  + 1
      NSUIV(NP1) = NS1
      NPRE(NS1)  = NP1
      NDF  = NDF - 1
      IF ( NDF .GT. 4 ) GO TO 14
C  --------------------------------------------------------------------
C    IL RESTE 4 SOMMETS SUR LA FRONTIERE 'COURANTE';
C    ON FORME ALORS 2 TRIANGLES EN COUPANT L'ANGLE LE PLUS GRAND
C  --------------------------------------------------------------------
      TEST = 0.
      DO 24 I=1,4
         IF ( ANGI(NC) .LT. TEST ) GO TO 24
         TEST = ANGI(NC)
         NCT  = NC
   24 NC  = NSUIV(NC)
      NS1 = NSUIV(NCT)
      NS2 = NSUIV(NS1)
      NO5S(5,NTRI ) = NCT
      NO5S(6,NTRI ) = NS1
      NO5S(7,NTRI ) = NS2
C  -------------------------------------------------------------------
C    LE TRIANGLE A-T-IL UN ANGLE SUPERIEUR A 180 DEGRES ?
C  -------------------------------------------------------------------
      CALL AIRETR(NCT,NS1,NS2,NTRI ,COORD,IER1)
      NTRI  = NTRI  + 1
      NO5S(5,NTRI ) = NCT
      NO5S(6,NTRI ) = NS2
      NO5S(7,NTRI ) = NPRE(NCT)
      CALL AIRETR(NCT,NS2,NPRE(NCT),NTRI ,COORD,IER)
      IER = MAX0(IER,IER1)
  241 CONTINUE
C
C    LE TABLEAU NO5S ( SAUF LES REFERENCES )
C    ---------------------------------------
      DO 26 I=1,NTRI
         NO5S(1,I) = 3
         NO5S(2,I) = 7
         NO5S(3,I) = NDSDE
         NO5S(4,I) = 3
         NO5S(8,I) = 2
         DO 25 K=9,14
            NO5S(K,I) = 0
   25    CONTINUE
   26 CONTINUE
C  ---------------------------------------------------------------------
C    REFERENCES DES SOMMETS ET DES ARETES
C  ---------------------------------------------------------------------
      NSDM1 = NSD - 1
C
      DO 42 I=1,NTRI
         IS1 = NO5S(5,I)
         IS2 = NO5S(6,I)
         IS3 = NO5S(7,I)
C
C       ON TESTE SI LE TRIANGLE EST FRONTALIER
C       --------------------------------------
         INEF = 0
         IEX1 = 0
         IEX2 = 0
         IEX3 = 0
C       LES REFERENCES DES SOMMETS      -----
         IF ( IS1 .LE. NSD ) THEN
            NO5S(12,I) = NOFS( IS1 )
            INEF = 1
            IEX1 = 1
         END IF
         IF ( IS2 .LE. NSD ) THEN
            NO5S(13,I) = NOFS( IS2 )
            INEF = 1
            IEX2 = 1
         END IF
         IF ( IS3 .LE. NSD ) THEN
            NO5S(14,I) = NOFS( IS3 )
            INEF = 1
            IEX3 = 1
         END IF
         NEF = NEF + INEF
C       LES REFERENCES DES ARETES       -----
         IF ( IEX1 .EQ. 1  .AND.  IEX2 .EQ. 1 ) THEN
            IDIF = IABS ( IS1 - IS2 )
            IF ( IDIF .EQ. 1 ) THEN
               NO5S(9,I) = NOFA( MIN(IS1,IS2) )
            ELSE IF ( IDIF .EQ. NSDM1 ) THEN
               NO5S(9,I) = NOFA( NSD )
            END IF
         END IF
         IF ( IEX1 .EQ. 1  .AND.  IEX3 .EQ. 1 ) THEN
            IDIF = IABS ( IS1 - IS3 )
            IF ( IDIF .EQ. 1 ) THEN
               NO5S(11,I) = NOFA( MIN(IS1,IS3) )
            ELSE IF ( IDIF .EQ. NSDM1 ) THEN
               NO5S(11,I) = NOFA( NSD )
            END IF
         END IF
         IF ( IEX2 .EQ. 1  .AND.  IEX3 .EQ. 1 ) THEN
            IDIF = IABS ( IS2 - IS3 )
            IF ( IDIF .EQ. 1 ) THEN
               NO5S(10,I) = NOFA( MIN(IS2,IS3) )
            ELSE IF ( IDIF .EQ. NSDM1 ) THEN
               NO5S(10,I) = NOFA( NSD )
            END IF
         END IF
   42 CONTINUE
C  *******************************************************************
C    COMPRESSION DES TABLEAUX NO5S ET COORD
C  *******************************************************************
      IF ( .NOT. COMPR ) GO TO 43
      NS2  = 2
      NOP  = NSD
      NS3  = 1
      EPS = .001
      CALL COMN54(NO5S,COORD,EPS,LIST,NS2,NOP,NS3,NCTOT,NTRI)
C
   43 IF ( IER .EQ. 1 ) THEN
         WRITE (IMPRIM,400)
      END IF
   44 NTRMAX = NTRI
      NSMAX  = NCTOT
C    DECALAGE DES TABLEAUX SI NSD = 4
      IF ( LDEC .NE. 0 ) THEN
         DO 45 J=14,LDEC+1,-1
            NO5S(J,2) = NO5S(J-LDEC,2)
   45    CONTINUE
         CALL TRTATA(NO5S(15-LDEC,1),NO5S(1,2),LDEC)
      END IF
      RETURN
C  %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C    LA TRIANGULATION EST ABANDONNEE
C  %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C
   46 WRITE (IMPRIM,200) NTRMAX
      RETURN
   47 WRITE (IMPRIM,100) NSMAX
      END
