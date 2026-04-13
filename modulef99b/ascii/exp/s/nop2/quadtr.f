      SUBROUTINE QUADTR(M,NARET,NELEM,NPNOP5,NPPOIN,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NQUA,
     +                  NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN QUADRANGLE AUTOUR DE 2 POINTS NON CONSECUTIFS
C  ---    OU DE 3 OU 4 POINTS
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
     +          NPPOIN(*),COOE(2,*),COOS(2,*),NPNUM(*),M(*)
C    ---------------------------------------------------
C    -----     QUADRANGLE AUTOUR DU POINT1         -----
C    ---------------------------------------------------
      L5E  = NPNOP5(2*NELEM)
      CALL TRTATA(NO5E,NO5S,L5E)
C    LES POINTS  ---------------
      NO5S( 5 )      = NO5E( 5 )
      CALL NOSNAR(NARET,NPPOIN,NO5E(5),NO5E(6),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP1    = NOEW - NOE
         COOS(1,NP1) = 0.5 * ( COOE(1,1) + COOE(1,2) )
         COOS(2,NP1) = 0.5 * ( COOE(2,1) + COOE(2,2) )
         NPNEW1 = NOEW
         CALL AFFPRO(M,NO5E,1,2,NP1,COOS,COOE,NBFRON,NNFRON
     +              ,NELEM,FONINT,FFRONT)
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
      CALL NOSNAR(NARET,NPPOIN,NO5E(5),NO5E(8),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP3 = NOEW - NOE
         COOS(1,NP3) = 0.5 * ( COOE(1,1) + COOE(1,4) )
         COOS(2,NP3) = 0.5 * ( COOE(2,1) + COOE(2,4) )
         NPNEW3 = NOEW
         CALL AFFPRO(M,NO5E,4,1,NP3,COOS,COOE,NBFRON,NNFRON,NELEM,
     +               FONINT,FFRONT)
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
      NO5S( 10) = NO5E( 10 )
      NO5S( 11) = 0
      NO5S( 12) = 0
      NO5S( 13) = NO5E( 13 )
      NO5S( 14) = NO5E( 14 )
      NO5S( 15) = NO5E( 10 )
      NO5S( 16) = 0
      NO5S( 17) = NO5E( 13 )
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
      IAS = L5E
      IA5S = IA5S + L5E
C    ----------------------------------------------------------------
C    -----       DEUXIEME QUADRANGLE                            -----
C    ----------------------------------------------------------------
      NQUA = NQUA + 1
      NEW  = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NPNEW1
      NO5S( IAS + 6 ) = NO5E( 6 )
      CALL NOSNAR(NARET,NPPOIN,NO5E(6),NO5E(7),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP4 = NOEW - NOE
         COOS(1,NP4) = 0.5 * ( COOE(1,2) + COOE(1,3) )
         COOS(2,NP4) = 0.5 * ( COOE(2,2) + COOE(2,3) )
         NPNEW4 = NOEW
         CALL AFFPRO(M,NO5E,2,3,NP4,COOS,COOE,NBFRON,NNFRON,NELEM,
     +               FONINT,FFRONT)
                                  ELSE
         NPNEW4 = NPNUM(NUMERO)
         NP4    = NPNEW4 - NOE
      END IF
      NO5S( IAS + 7 ) = NPNEW4
      NO5S( IAS + 8 ) = NPNEW2
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 6
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 5
C    LES SOMMETS   -------------
      NO5S( IAS + 10) = 0
      NO5S( IAS + 11) = NO5E( 11 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      GO TO 6
C    LES ARETES ET LES SOMMETS -
    5 CONTINUE
      NO5S( IAS + 10) = NO5E( 10 )
      NO5S( IAS + 11) = NO5E( 11 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      NO5S( IAS + 14) = NO5E( 10 )
      NO5S( IAS + 15) = NO5E( 15 )
      NO5S( IAS + 16) = NO5E( 11 )
      NO5S( IAS + 17) = 0
    6 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW)      = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX2    = MAX(NPOS(2) - 1,0)
      NUM2   = NEW
      IAAFF2 = IAS + 1
C
      IAS = IAS + L5E
      IA5S = IA5S + L5E
C    ----------------------------------------------------------------
C    -----       TROISIEME QUADRANGLE                           -----
C    ----------------------------------------------------------------
      NQUA = NQUA + 1
      NEW  = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NPNEW4
      NO5S( IAS + 6 ) = NO5E( 7 )
      CALL NOSNAR(NARET,NPPOIN,NO5E(7),NO5E(8),NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP5 = NOEW - NOE
         COOS(1,NP5) = 0.5 * ( COOE(1,4) + COOE(1,3) )
         COOS(2,NP5) = 0.5 * ( COOE(2,4) + COOE(2,3) )
         NPNEW5 = NOEW
         CALL AFFPRO(M,NO5E,3,4,NP5,COOS,COOE,NBFRON,NNFRON,NELEM,
     +               FONINT,FFRONT)
                                  ELSE
         NPNEW5 = NPNUM(NUMERO)
         NP5    = NPNEW5 - NOE
      END IF
      NO5S( IAS + 7 ) = NPNEW5
      NO5S( IAS + 8 ) = NPNEW2
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 8
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 7
C    LES SOMMETS   -------------
      NO5S( IAS + 10) = 0
      NO5S( IAS + 11) = NO5E( 12 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      GO TO 8
C    LES ARETES ET LES SOMMETS -
    7 CONTINUE
      NO5S( IAS + 10) = NO5E( 11 )
      NO5S( IAS + 11) = NO5E( 12 )
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      NO5S( IAS + 14) = NO5E( 11 )
      NO5S( IAS + 15) = NO5E( 16 )
      NO5S( IAS + 16) = NO5E( 12 )
      NO5S( IAS + 17) = 0
    8 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW     ) = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX3    = MAX(NPOS(3) - 1 ,0)
      NUM3   = NEW
      IAAFF3 = IAS + 1
C
      IA5S = IA5S + L5E
      IAS  = IAS + L5E
C    ----------------------------------------------------------------
C    -----       QUATRIEME QUADRANGLE                           -----
C    ----------------------------------------------------------------
      NQUA = NQUA + 1
      NEW  = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),L5E)
C    LES POINTS  ---------------
      NO5S( IAS + 5 ) = NO5E( 8 )
      NO5S( IAS + 6 ) = NPNEW3
      NO5S( IAS + 7 ) = NPNEW2
      NO5S( IAS + 8 ) = NPNEW5
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 10
C    LES REFERENCES  -----------
      INING = NO5E( 9 )
      IF ( INING .EQ. 2 ) GO TO 9
C    LES SOMMETS   -------------
      NO5S( IAS + 10) = NO5E( 13 )
      NO5S( IAS + 11) = 0
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = 0
      GO TO 10
C    LES ARETES ET LES SOMMETS -
    9 CONTINUE
      NO5S( IAS + 10) = NO5E( 13 )
      NO5S( IAS + 11) = 0
      NO5S( IAS + 12) = 0
      NO5S( IAS + 13) = NO5E( 12 )
      NO5S( IAS + 14) = NO5E( 17 )
      NO5S( IAS + 15) = NO5E( 13 )
      NO5S( IAS + 16) = 0
      NO5S( IAS + 17) = NO5E( 12 )
   10 CONTINUE
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW     ) = L5E
C
C    PLUSIEURS AFFINAGES ?
C    ---------------------
      MX4    = MAX(NPOS(4) - 1 ,0)
      NUM4   = NEW
      IAAFF4 = IAS + 1
C
      IA5S = IA5S + L5E
      IAS  = IAS + L5E
C    ----------------------------------------------------------------
C    ------               PLUSIEURS AFFINAGES                  ------
C    ----------------------------------------------------------------
      DO 11 J=1,4
         NPOS(J) = 0
   11 CONTINUE
      IF ( MX1 .NE. 0 ) THEN
C    AFFINER LE QUADRANGLE 1 AUTOUR DU SOMMET 1  ----
         NPOS(1) = MX1
         CALL CARET3(4,NPOS,NO5S(IAAFF1+4),NARET,NAMAJ,NPPOIN)
         IA5EE  = IAAFF1
         DO 30 J=1,2
            COOE(J,6) = COOE(J,2)
            COOE(J,7) = COOE(J,3)
            COOE(J,8) = COOE(J,4)
            COOE(J,2) = COOS(J,NP1)
            COOE(J,3) = COOS(J,NP2)
            COOE(J,4) = COOS(J,NP3)
   30    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   31    CONTINUE
         IASAUV = IA5S
         CALL QUADUN(M,NARET,NUM1,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NQUA,
     +               IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 32
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 31
   32    CONTINUE
         DO 33 J=1,2
            DO 33 K=2,4
               COOE(J,K) = COOE(J,K+4)
   33    CONTINUE
      END IF
      IF ( MX2 .NE. 0 ) THEN
C    AFFINER LE QUADRANGLE 2 AUTOUR DU SOMMET 2  ----
         NPOS(1) = 0
         NPOS(2) = MX2
         CALL CARET3(4,NPOS,NO5S(IAAFF2+4),NARET,NAMAJ,NPPOIN)
         IA5EE  = IAAFF2
         DO 40 J=1,2
            COOE(J,5) = COOE(J,1)
            COOE(J,6) = COOE(J,2)
            COOE(J,7) = COOE(J,3)
            COOE(J,8) = COOE(J,4)
            COOE(J,1) = COOS(J,NP1)
            COOE(J,3) = COOS(J,NP4)
            COOE(J,4) = COOS(J,NP2)
   40    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   41    CONTINUE
         IASAUV = IA5S
         CALL QUADUN(M,NARET,NUM2,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NQUA,
     +               IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 42
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 41
   42    CONTINUE
         DO 43 J=1,2
            DO 43 K=1,4
               COOE(J,K) = COOE(J,K+4)
   43    CONTINUE
      END IF
      IF ( MX3 .NE. 0 ) THEN
C    AFFINER LE QUADRANGLE 3 AUTOUR DU SOMMET 3  ----
         NPOS(1) = 0
         NPOS(2) = MX3
         CALL CARET3(4,NPOS,NO5S(IAAFF3+4),NARET,NAMAJ,NPPOIN)
         IA5EE  = IAAFF3
         DO 50 J=1,2
            COOE(J,5) = COOE(J,1)
            COOE(J,6) = COOE(J,2)
            COOE(J,7) = COOE(J,3)
            COOE(J,8) = COOE(J,4)
            COOE(J,1) = COOS(J,NP4)
            COOE(J,2) = COOE(J,3)
            COOE(J,3) = COOS(J,NP5)
            COOE(J,4) = COOS(J,NP2)
   50    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   51    CONTINUE
         IASAUV = IA5S
         CALL QUADUN(M,NARET,NUM3,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NQUA,
     +               IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) GO TO 52
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 51
   52    CONTINUE
         DO 53 J=1,2
            DO 53 K=1,4
               COOE(J,K) = COOE(J,K+4)
   53    CONTINUE
      END IF
      IF ( MX4 .NE. 0 ) THEN
C    AFFINER LE QUADRANGLE 4 AUTOUR DU SOMMET 4  ----
         NPOS(2) = 0
         NPOS(1) = MX4
         CALL CARET3(4,NPOS,NO5S(IAAFF4+4),NARET,NAMAJ,NPPOIN)
         IA5EE  = IAAFF4
         DO 60 J=1,2
            COOE(J,5) = COOE(J,1)
            COOE(J,6) = COOE(J,2)
            COOE(J,7) = COOE(J,3)
            COOE(J,8) = COOE(J,4)
            COOE(J,1) = COOE(J,4)
            COOE(J,2) = COOS(J,NP3)
            COOE(J,3) = COOS(J,NP2)
            COOE(J,4) = COOS(J,NP5)
   60    CONTINUE
         IDOUB = 1
         IA5SE = IAS + 1
   61    CONTINUE
         IASAUV = IA5S
         CALL QUADUN(M,NARET,NUM4,NPNOP5,NPPOIN,NPNUM,NPOS,COOE,COOS,
     +               NO5S(IA5EE),NO5S(IA5SE),IA5S,NEW,NOE,NOEW,NQUA,
     +               IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C         IAS = IAS + IA5S - IASAUV
         IF ( IDOUB .EQ. 0 ) RETURN
         IA5EE = IA5SE
         IA5SE = IA5EE + IA5S - IASAUV
         GO TO 61
      END IF
      END
