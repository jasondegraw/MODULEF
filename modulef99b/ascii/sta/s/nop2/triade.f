      SUBROUTINE TRIADE(M,NQUAD,NARET,NELEM,NPNOP5,NPPOIN ,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NTRI,
     +                  NQUA,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN TRIANGLE AUTOUR DE 2 OU 3 POINTS MXI FOIS
C  ---
C  IN :
C  --
C  M      : SUPER TABLEAU DE TRAVAIL
C  NARET  : TABLEAU DES ARETES
C  NELEM  : NUMERO DE L' ELEMENT TRAITE
C  NPNOP5 : POINTEUR  ( ADRESSE ET LONGUEUR )
C  NPPOIN : POINTEUR SUR LES POINTS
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
C  FFRONT : FONCTION UTILISATEURS SI NECESSAIRE     C  OUT :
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
      DIMENSION NARET(2,*),NPNOP5(*),NO5E(*),NO5S(*),NPOS(*),
     +          NPPOIN (*),COOE(2,*),COOS(2,*),NPNUM(*),NNFRON(*),M(*)
C    ---------------------------------------------------
C    -----       PREMIER TRIANGLE                  -----
C    ---------------------------------------------------
      L5E  = NPNOP5(2*NELEM)
      CALL TRTATA(NO5E,NO5S,L5E)
C    LES POINTS  ---------------
      CALL NOSNAR(NARET,NPPOIN ,NO5E(5),NO5E(6),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP1    = NOEW - NOE
         COOS(1,NP1) = 0.5 * ( COOE(1,1) + COOE(1,2) )
         COOS(2,NP1) = 0.5 * ( COOE(2,1) + COOE(2,2) )
         NPNEW1 = NOEW
         CALL AFFPRO(M,NO5E,1,2,NP1,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW1 = NPNUM(NUMERO)
         NP1    = NPNEW1 - NOE
      END IF
      NO5S( 6 ) = NPNEW1
      CALL NOSNAR(NARET,NPPOIN ,NO5E(5),NO5E(7),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP3    = NOEW - NOE
         COOS(1,NP3) = 0.5 * ( COOE(1,1) + COOE(1,3) )
         COOS(2,NP3) = 0.5 * ( COOE(2,1) + COOE(2,3) )
         NPNEW3 = NOEW
         CALL AFFPRO(M,NO5E,3,1,NP3,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW3 = NPNUM(NUMERO)
         NP3    = NPNEW3 - NOE
      END IF
      NO5S( 7 ) = NPNEW3
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 4
C    LES REFERENCES  -----------
      INING = NO5E( 8 )
      IF ( INING .EQ. 2 ) GO TO 3
C    LES SOMMETS   -------------
      NO5S( 9 ) = NO5E( 9 )
      NO5S( 10) = 0
      NO5S( 11) = 0
      GO TO 4
C    LES ARETES ET LES SOMMETS -
    3 CONTINUE
      NO5S( 9 ) = NO5E( 9 )
      NO5S( 10) = 0
      NO5S( 11) = NO5E( 11 )
      NO5S( 12) = NO5E( 12 )
      NO5S( 13) = NO5E( 9 )
      NO5S( 14) = NO5E( 11 )
    4 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NELEM - 1 ) = IA5S
      NPNOP5(2*NELEM)      = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX1    = MAX(NPOS(1) - 1,0)
      NUM1   = NELEM
      IAAFF1 = 1
C
      IAS  = L5E
      IA5S = IA5S + L5E
C    ---------------------------------------------------
C    -----       DEUXIEME TRIANGLE                 -----
C    ---------------------------------------------------
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NPNEW1
      CALL NOSNAR(NARET,NPPOIN ,NO5E(6),NO5E(7),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP2    = NOEW - NOE
         COOS(1,NP2) = 0.5 * ( COOE(1,2) + COOE(1,3) )
         COOS(2,NP2) = 0.5 * ( COOE(2,2) + COOE(2,3) )
         NPNEW2 = NOEW
         CALL AFFPRO(M,NO5E,2,3,NP2,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW2 = NPNUM(NUMERO)
         NP2    = NPNEW2 - NOE
      END IF
      NO5S( IAS + 7 ) = NPNEW2
      IF ( NMAE .EQ. 0 ) GO TO 6
C    LES REFERENCES  -----------
      INING = NO5E( 8 )
      IF ( INING .EQ. 2 ) GO TO 5
C    LES SOMMETS   -------------
      NO5S( IAS + 9 ) = 0
      NO5S( IAS + 10) = NO5E( 10 )
      NO5S( IAS + 11) = 0
      GO TO 6
C    LES ARETES ET LES SOMMETS -
    5 CONTINUE
      NO5S( IAS + 9 ) = NO5E( 9 )
      NO5S( IAS + 10) = NO5E( 10 )
      NO5S( IAS + 11) = 0
      NO5S( IAS + 12) = NO5E( 9 )
      NO5S( IAS + 13) = NO5E( 13 )
      NO5S( IAS + 14) = NO5E( 10 )
    6 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NTRI = NTRI + 1
      NEW  = NEW  + 1
      NPNOP5( 2*NEW - 1 ) = IA5S
      NPNOP5( 2*NEW )     = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX2    = MAX(NPOS(2) - 1,0)
      NUM2   = NEW
      IAAFF2 = IAS + 1
C
      IA5S = IA5S + L5E
      IAS  = IAS + L5E
C    ---------------------------------------------------
C    -----      TROISIEME TRIANGLE                 -----
C    ---------------------------------------------------
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NPNEW1
      NO5S( IAS + 6 ) = NPNEW2
      NO5S( IAS + 7 ) = NPNEW3
      NMAES = NMAE
      L5S   = L5E
      IF ( NMAE .EQ. 0 ) GO TO 8
C    LES REFERENCES  -----------
      INING = NO5E( 8 )
      IF ( INING .EQ. 2 ) GO TO 7
C    LES SOMMETS   -------------
      L5S  = L5E - 4
      NMAES = 0
      GO TO 8
C    LES ARETES ET LES SOMMETS -
    7 CONTINUE
      NO5S( IAS + 9 ) = NO5E( 9 )
      NO5S( IAS + 10) = NO5E( 10 )
      NO5S( IAS + 11) = NO5E( 11 )
      L5S  = L5E - 3
      NMAES = NMAE - 3
      NO5S( IAS + 8 ) = 3
    8 CONTINUE
      NO5S( IAS + 2 ) = NMAES
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NTRI = NTRI + 1
      NEW  = NEW  + 1
      NPNOP5( 2*NEW - 1 ) = IA5S
      NPNOP5( 2*NEW )     = L5S
      IA5S = IA5S + L5S
      IAS  = IAS + L5S
C    ---------------------------------------------------
C    -----      QUATRIEME TRIANGLE                 -----
C    ---------------------------------------------------
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NPNEW2
      NO5S( IAS + 6 ) = NO5E( 7 )
      NO5S( IAS + 7 ) = NPNEW3
      IF ( NMAE .EQ. 0 ) GO TO 10
C    LES REFERENCES  -----------
      INING = NO5E( 8 )
      IF ( INING .EQ. 2 ) GO TO 9
C    LES SOMMETS   -------------
      NO5S( IAS + 9 ) = 0
      NO5S( IAS + 10 ) = NO5E( 11 )
      NO5S( IAS + 11 ) = 0
      GO TO 10
C    LES ARETES ET LES SOMMETS -
    9 CONTINUE
      NO5S( IAS + 9 ) = NO5E( 10 )
      NO5S( IAS + 10) = NO5E( 11 )
      NO5S( IAS + 11) = 0
      NO5S( IAS + 12) = NO5E( 10 )
      NO5S( IAS + 13) = NO5E( 14 )
      NO5S( IAS + 14) = NO5E( 11 )
   10 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NTRI = NTRI + 1
      NEW  = NEW  + 1
      NPNOP5( 2*NEW - 1 ) = IA5S
      NPNOP5( 2*NEW )     = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX4    = MAX(NPOS(3) - 1,0)
      NUM4   = NEW
      IAAFF4 = IAS + 1
C
      IA5S = IA5S + L5E
      IAS= IAS + L5E
C    ---------------------------------------------------
C    -----      PLUSIEURS AFFINAGES                -----
C    ---------------------------------------------------
      IF (MX1 .NE. 0) THEN
C    AFFINER LE PREMIER TRIANGLE AUTOUR DU SOMMET 1 ---
         NPOS(1) = MX1
         NPOS(2) = 0
         NPOS(3) = 0
         CALL CARET3(3,NPOS,NO5S(IAAFF1+4),NARET,NAMAJ,NPPOIN)
         IA5EE = IAAFF1
         DO 20 J=1,2
            COOE(J,1) = COOE(J,1)
            COOE(J,5) = COOE(J,2)
            COOE(J,6) = COOE(J,3)
            COOE(J,2) = COOS(J,NP1)
            COOE(J,3) = COOS(J,NP3)
   20    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   21    CONTINUE
         IASAUV = IA5S
         CALL TRIAUN(M,NQUAD,NARET,NUM1,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,
     +               COOS,NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,
     +               NTRI,NQUA,IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 22
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 21
   22    CONTINUE
         DO 23 J=1,2
            DO 23 K=2,3
               COOE(J,K) = COOE(J,K+3)
   23    CONTINUE
      END IF
      IF (MX2 .NE. 0) THEN
C    AFFINER LE DEUXIEME TRIANGLE AUTOUR DU SOMMET 2 --
         NPOS(1) = 0
         NPOS(2) = MX2
         NPOS(3) = 0
         CALL CARET3(3,NPOS,NO5S(IAAFF2+4),NARET,NAMAJ,NPPOIN)
         IA5EE = IAAFF2
         DO 30 J=1,2
            COOE(J,4) = COOE(J,1)
            COOE(J,6) = COOE(J,3)
            COOE(J,1) = COOS(J,NP1)
            COOE(J,2) = COOE(J,2)
            COOE(J,3) = COOS(J,NP2)
   30    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   31    CONTINUE
         IASAUV = IA5S
         CALL TRIAUN(M,NQUAD,NARET,NUM2,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,
     +               COOS,NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,
     +               NTRI,NQUA,IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 32
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 31
   32    CONTINUE
         DO 33 J=1,2
            DO 33 K=1,3,2
               COOE(J,K) = COOE(J,K+3)
   33    CONTINUE
      END IF
      IF (MX4 .NE. 0) THEN
C    AFFINER LE TROISIEME TRIANGLE AUTOUR DU SOMMET 2 --
         NPOS(1) = 0
         NPOS(2) = MX4
         NPOS(3) = 0
         CALL CARET3(3,NPOS,NO5S(IAAFF4+4),NARET,NAMAJ,NPPOIN)
         IA5EE = IAAFF4
         DO 40 J=1,2
            COOE(J,1) = COOS(J,NP2)
            COOE(J,2) = COOE(J,3)
            COOE(J,3) = COOS(J,NP3)
   40    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   41    CONTINUE
         IASAUV = IA5S
         CALL TRIAUN(M,NQUAD,NARET,NUM4,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,
     +               COOS,NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,
     +               NTRI,NQUA,IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) RETURN
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 41
      END IF
      END
