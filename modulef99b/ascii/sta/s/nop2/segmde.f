      SUBROUTINE SEGMDE(M,NELEM,NPNOP5,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NSEG,
     +                  NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN SEGMENT AUTOUR DE 2 POINTS NDEC FOIS
C  ---
C  IN :
C  --
C  M      : SUPER TABLEAU DE TRAVAIL
C  NELEM  : NUMERO DE L' ELEMENT TRAITE
C  NPNOP5 : POINTEUR  ( ADRESSE ET LONGUEUR ) SUR NOP5
C  NPNUM  : POINTEUR SUR LES NUMEROS DES NOUVEAUX POINTS
C  NPOS   : POSITION DU POINT A TRAITER ET SA MULTIPLICITE ( NDEC )
C  COOE   : COORDONNEES DES POINTS DE L' ELEMENT
C  NO5E   : NOP5 DE L' ELEMENT
C  NEW    : PREMIER NUMERO D' ELEMENT LIBRE ( - 1 )
C  NOEW   : PREMIER NUMERO DE NOEUD LIBRE ( - 1 )
C  IDOUB  : PLUSIEURS AFFINAGES ?
C  NBFRON : NOMBRE DE FRONTIERES COURBES
C  NNFRON : NUMERO DES FRONTIERES COURBES
C  FONINT : .TRUE. ON UTILISE LES FONCTIONS INTERPRETES
C           .FALSE. FONCTIONS UTILISATEURS
C  FFRONT : FONCTION UTILISATEURS SI NECESSAIRE
C  OUT :
C  ---
C  NO5S   : NOP5 DES ELEMENTS DE SORTIE
C  IA5S   : MIS A JOUR
C  NPNOP5 : POINTEUR MIS A JOUR
C  NEW,NOEW,NSEG  : MIS A JOUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  . INRIA . 1988
C  ...................................................................
      EXTERNAL FFRONT
      LOGICAL FONINT
      DIMENSION  NPNOP5(*),NO5E(*),NO5S(*),NPOS(*),NNFRON(*),
     +          NPERM(2,2),COOE(2,*),COOS(2,*),NPNUM(*),M(*)
      DATA NPERM/ 1,2,  2,1 /
C
C    POSITION ET MULTIPLICITE
C    ------------------------
      DO 1 J=1,2
         IF ( NPOS(J) .NE. 0 ) GO TO 2
    1 CONTINUE
    2 CONTINUE
      NUMP0  = NPERM(J,1)
      NUMP1  = NPERM(J,2)
C    ---------------------------------------------------
C    -----       SEGMENT AUTOUR DE CE POINT        -----
C    ---------------------------------------------------
C    REMARQUE : RECOPIE PUR ET SIMPLE DE SEGMUN POUR
C               LE PREMIER DECOUPAGE
      L5E  = NPNOP5(2*NELEM)
      CALL TRTATA(NO5E,NO5S,L5E)
C    LES POINTS  ---------------
      NO5S( 5 )      = NO5E( 4 + NUMP0 )
C      IEX1 = NO5E( 4 + NUMP0 )
C      IEX2 = NO5E( 4 + NUMP1 )
C
         NOEW = NOEW + 1
         NUMERO = NOEW
         NPNUM(NUMERO) = NOEW
         NP1    = NOEW - NOE
         COOS(1,NP1) = 0.5 * ( COOE(1,NUMP0) + COOE(1,NUMP1) )
         COOS(2,NP1) = 0.5 * ( COOE(2,NUMP0) + COOE(2,NUMP1) )
         NPNEW1 = NOEW
C
      NO5S( 6 ) = NPNEW1
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 4
C    LES REFERENCES  -----------
      INING = NO5E( 7 )
C    LES SOMMETS   -------------
      NO5S( 8 ) = NO5E( 7 + NUMP0 )
      NO5S( 9)  = 0
    4 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
   10 CONTINUE
      NPNOP5(2*NELEM - 1 ) = IA5S
      NPNOP5(2*NELEM)      = L5E
C     ---   MULTIPLICITE ? :
      MX1    = MAX(NPOS(1)-1,0)
      NUM1   = NELEM
      IAAFF1 = 1
C
      IAS  = L5E
      IA5S = IA5S + L5E
C    ---------------------------------------------------
C    -----       LE SEGMENT RESTANT                -----
C    ---------------------------------------------------
      NMAE = NO5E( 2 )
      NSEG = NSEG + 1
      NEW  = NEW + 1
      NO5S( IAS + 1 ) = 2
      NO5S( IAS + 3 ) = NO5E( 3 )
      NO5S( IAS + 4 ) = 2
      NO5S( IAS + 5 ) = NPNEW1
      NO5S( IAS + 6 ) = NO5E( 4 + NUMP1 )
      IF ( NMAE .EQ. 0 ) GO TO 13
      NO5S( IAS + 8 ) = 0
      NO5S( IAS + 9 ) = NO5E( 7 + NUMP1 )
      NO5S( IAS + 7 ) = INING
   13 CONTINUE
      NO5S( IAS + 2 )   = NMAE
      L5S = NMAE + 6
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW )     = L5S
C     ---   MULTIPLICITE ? :
      MX2    = MAX(NPOS(2)-1,0)
      NUM2   = NEW
      IAAFF2 = IAS + 1
C
      IA5S = IA5S + L5S
      IAS  = IAS  + L5S
C     ----------------------------------------------------------
C     CAS DE MULTIPLICITE
C     ----------------------------------------------------------
      IF ( MX1 .NE. 0 ) THEN
         NPOS(1) = MX1
         NPOS(2) = 0
         IA5EE   = IAAFF1
         DO 20 J=1,2
            COOE(J,1) = COOE(J,1)
            COOE(J,3) = COOE(J,2)
            COOE(J,2) = COOS(J,NP1)
   20    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   21    CONTINUE
         IASAUV = IA5S
         CALL SEGMUN(M,NUM1,NPNOP5,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NSEG,
     +               IDOUB,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 22
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 21
   22    CONTINUE
         DO 23 J=1,2
            COOE(J,2) = COOE(J,3)
   23    CONTINUE
      END IF
      IF ( MX2 .NE. 0 ) THEN
         NPOS(1) = 0
         NPOS(2) = MX2
         IA5EE   = IAAFF2
         DO 30 J=1,2
            COOE(J,1) = COOS(J,NP1)
            COOE(J,2) = COOE(J,2)
   30    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   31    CONTINUE
         IASAUV = IA5S
         CALL SEGMUN(M,NUM2,NPNOP5,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NSEG,
     +               IDOUB,NBFRON,NNFRON,FONINT,FFRONT)
C         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) RETURN
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 31
      END IF
      END
