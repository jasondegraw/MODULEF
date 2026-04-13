      SUBROUTINE SEGMUN(M,NELEM,NPNOP5,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NSEG,
     +                  IDOUB,NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN SEGMENT AUTOUR D' UN POINT NDEC FOIS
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
      LOGICAL  FONINT
      DIMENSION NPNOP5(*),NO5E(*),NO5S(*),NPOS(*),NNFRON(*),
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
      MULTI  = NPOS(J)
C    ---------------------------------------------------
C    -----       SEGMENT AUTOUR DE CE POINT        -----
C    ---------------------------------------------------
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
      ICOOR = 0
C
C    MISE A JOUR DES ARETES ET DE COOE
C    ---------------------------------
      IF ( MULTI .EQ. 1 ) THEN
         IDOUB = 0
         GO TO 10
      END IF
      IF ( IDOUB .EQ. MULTI )  IDOUB = 0
      IF ( IDOUB .EQ. 0 ) GO TO 10
      NPOS(1) = NPOS(NUMP0) - 1
      NPOS(2) = 0
C
      ICOOR = 1
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
   10 CONTINUE
      NPNOP5(2*NELEM - 1 ) = IA5S
      NPNOP5(2*NELEM)      = L5E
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
      IA5S = IA5S + L5S
      IF ( ICOOR .EQ. 1 ) THEN
         DO 6 J=1,2
            XY        = COOE(J,NUMP0)
            COOE(J,1) = XY
            COOE(J,2) = COOS(J,NP1)
    6    CONTINUE
      END IF
C
      END
