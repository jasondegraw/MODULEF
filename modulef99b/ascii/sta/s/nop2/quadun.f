      SUBROUTINE QUADUN(M,NARET,NELEM,NPNOP5,NPPOIN,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NQUA,
     +                  IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN QUADRANGLE AUTOUR D' UN POINT NDEC FOIS
C  ---
C  IN :
C  --
C  M      : SUPER TABLEAU DE TRAVAIL
C  NARET  : TABLEAU DES ARETES
C  NELEM  : NUMERO DE L' ELEMENT TRAITE
C  NPNOP5 : POINTEUR  ( ADRESSE ET LONGUEUR ) SUR NOP5
C  NPPOIN : POINTEUR SUR LES POINTS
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
C  NARET  : MIS A JOUR
C  NPNOP5 : POINTEUR MIS A JOUR
C  NEW,NOEW,NTRI,NQUA  : MIS A JOUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  . INRIA . JUIN 83
C  ...................................................................
      EXTERNAL FFRONT
      LOGICAL FONINT
      DIMENSION NARET(2,*),NPNOP5(*),NO5E(*),NO5S(*),NPOS(*),NNFRON(*),
     +          NPERM(4,4),NPPOIN(*),COOE(2,*),COOS(2,*),NPNUM(*),M(*)
      DATA NPERM/ 1,2,3,4,  2,3,4,1,  3,4,1,2,  4,1,2,3/
C
C    POSITION ET MULTIPLICITE
C    ------------------------
      DO 1 J=1,4
         IF ( NPOS(J) .NE. 0 ) GO TO 2
    1 CONTINUE
    2 CONTINUE
      NUMP0  = NPERM(J,1)
      NUMP1  = NPERM(J,2)
      NUMP2  = NPERM(J,3)
      NUMP3  = NPERM(J,4)
      MULTI  = NPOS(J)
C    ---------------------------------------------------
C    -----     QUADRANGLE AUTOUR DE CE POINT       -----
C    ---------------------------------------------------
      L5E  = NPNOP5(2*NELEM)
      CALL TRTATA(NO5E,NO5S,L5E)
C    LES POINTS  ---------------
      NO5S( 5 )      = NO5E( 4 + NUMP0 )
      IEX1 = NO5E( 4 + NUMP0 )
      IEX2 = NO5E( 4 + NUMP1 )
      CALL NOSNAR(NARET,NPPOIN,IEX1,IEX2,NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP1    = NOEW - NOE
         COOS(1,NP1) = 0.5 * ( COOE(1,NUMP0) + COOE(1,NUMP1) )
         COOS(2,NP1) = 0.5 * ( COOE(2,NUMP0) + COOE(2,NUMP1) )
         NPNEW1 = NOEW
         CALL AFFPRO(M,NO5E,NUMP0,NUMP1,NP1,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW1 = NPNUM(NUMERO)
         NP1    = NPNEW1 - NOE
      END IF
      NO5S( 6 ) = NPNEW1
C
      NOEW   = NOEW + 1
      NPNEW2 = NOEW
      NP2    = NOEW - NOE
      COOS(1,NP2) = 0.25*(COOE(1,1) + COOE(1,2) + COOE(1,3) + COOE(1,4))
      COOS(2,NP2) = 0.25*(COOE(2,1) + COOE(2,2) + COOE(2,3) + COOE(2,4))
      NO5S( 7 ) = NPNEW2
C
      IEX1 = NO5E( 4 + NUMP3 )
      IEX2 = NO5E( 4 + NUMP0 )
      CALL NOSNAR(NARET,NPPOIN,IEX1,IEX2,NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP3 = NOEW - NOE
         COOS(1,NP3) = 0.5 * ( COOE(1,NUMP0) + COOE(1,NUMP3) )
         COOS(2,NP3) = 0.5 * ( COOE(2,NUMP0) + COOE(2,NUMP3) )
         NPNEW3 = NOEW
         CALL AFFPRO(M,NO5E,NUMP3,NUMP0,NP3,COOS,COOE,NBFRON,NNFRON,
     +              NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW3 = NPNUM(NUMERO)
         NP3    = NPNEW3 - NOE
      END IF
      NO5S( 8 ) = NPNEW3
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 4
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 3
C    LES SOMMETS   -------------
      NO5S( 10) = NO5E( 10 )
      NO5S( 11) = 0
      NO5S( 12) = 0
      NO5S( 13) = 0
      GO TO 4
C    LES ARETES ET LES SOMMETS -
    3 CONTINUE
      NO5S( 10) = NO5E( 9 + NUMP0 )
      NO5S( 11) = 0
      NO5S( 12) = 0
      NO5S( 13) = NO5E( 9 + NUMP3 )
      NO5S( 14) = NO5E( 13 + NUMP0 )
      NO5S( 15) = NO5E( 9 + NUMP0 )
      NO5S( 16) = 0
      NO5S( 17) = NO5E( 9 + NUMP3 )
    4 CONTINUE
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
      NPOS(3) = 0
      NPOS(4) = 0
      CALL CARET3(4,NPOS,NO5S(5),NARET,NAMAJ,NPPOIN)
C
      DO 60 J=1,2
         COOE(J,1) = COOE(J,NUMP0)
         COOE(J,2) = COOS(J,NP1)
         COOE(J,3) = COOS(J,NP2)
         COOE(J,4) = COOS(J,NP3)
   60 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
   10 CONTINUE
      NPNOP5(2*NELEM - 1 ) = IA5S
      NPNOP5(2*NELEM)      = L5E
      IAS = L5E
      IA5S = IA5S + L5E
C    ----------------------------------------------------------------
C    -----       DEUXIEME QUADRANGLE                            -----
C    ----------------------------------------------------------------
      NQUA = NQUA + 1
      NEW  = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NO5E( 4 + NUMP1 )
      NO5S( IAS + 6 ) = NO5E( 4 + NUMP2 )
      NO5S( IAS + 7 ) = NPNEW2
      NO5S( IAS + 8 ) = NPNEW1
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 6
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 5
C    LES SOMMETS   -------------
      NO5S( IAS + 10) = NO5E( 9 + NUMP1 )
      NO5S( IAS + 11) = NO5E( 9 + NUMP2 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      GO TO 6
C    LES ARETES ET LES SOMMETS -
    5 CONTINUE
      NO5S( IAS + 10) = NO5E( 9 + NUMP1 )
      NO5S( IAS + 11) = 0
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = NO5E( 9 + NUMP0 )
      NO5S( IAS + 14) = NO5E( 13 + NUMP1 )
      NO5S( IAS + 15) = NO5E( 13 + NUMP2 )
      NO5S( IAS + 16) = 0
      NO5S( IAS + 17) = NO5E( 9 + NUMP0 )
    6 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW)      = L5E
      IAS = IAS + L5E
      IA5S = IA5S + L5E
C    ----------------------------------------------------------------
C    -----       TROISIEME QUADRANGLE                           -----
C    ----------------------------------------------------------------
      NQUA = NQUA + 1
      NEW  = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NO5E( 4 + NUMP2 )
      NO5S( IAS + 6 ) = NO5E( 4 + NUMP3 )
      NO5S( IAS + 7 ) = NPNEW3
      NO5S( IAS + 8 ) = NPNEW2
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 8
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 7
C    LES SOMMETS   -------------
      NO5S( IAS + 10) = NO5E( 9 + NUMP2 )
      NO5S( IAS + 11) = NO5E( 9 + NUMP3 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      GO TO 8
C    LES ARETES ET LES SOMMETS -
    7 CONTINUE
      NO5S( IAS + 10) = NO5E( 9 + NUMP2 )
      NO5S( IAS + 11) = NO5E( 9 + NUMP3 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      NO5S( IAS + 14) = NO5E( 13 + NUMP2 )
      NO5S( IAS + 15) = NO5E( 13 + NUMP3 )
      NO5S( IAS + 16) = NO5E( 9 + NUMP3 )
      NO5S( IAS + 17) = 0
    8 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW     ) = L5E
      IA5S = IA5S + L5E
      END
