      SUBROUTINE TRIAUN(M,NQUAD,NARET,NELEM,NPNOP5,NPPOIN,NPNUM,NPOS,
     +                  COOE,COOS,NO5E,NO5S,IA5S,NEW,NOE,NOEW,NTRI,NQUA,
     +                  IDOUB,NAMAJ,NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DECOUPER UN TRIANGLE AUTOUR D' UN POINT NDEC FOIS
C  ---
C  IN :
C  --
C  M      : SUPER TABLEAU DE TRAVAIL
C  NQUAD  : 1 QUADRANGLE ADMIS  ( 0 SINON )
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
     +          NPERM(3,3),NPPOIN(*),COOE(2,*),COOS(2,*),NPNUM(*),M(*)
      DATA NPERM/ 1,2,3,  2,3,1,  3,1,2 /
C
C    POSITION ET MULTIPLICITE
C    ------------------------
      DO 1 J=1,3
         IF ( NPOS(J) .NE. 0 ) GO TO 2
    1 CONTINUE
    2 CONTINUE
      NUMP0  = NPERM(J,1)
      NUMP1  = NPERM(J,2)
      NUMP2  = NPERM(J,3)
      MULTI  = NPOS(J)
C    ---------------------------------------------------
C    -----       TRIANGLE AUTOUR DE CE POINT       -----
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
         CALL AFFPRO(M,NO5E,NUMP0,NUMP1,NP1,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
         NPNEW1 = NOEW
                                  ELSE
         NPNEW1 = NPNUM(NUMERO)
         NP1    = NPNEW1 - NOE
      END IF
      NO5S( 6 ) = NPNEW1
      IEX1 = NO5E( 4 + NUMP2 )
      IEX2 = NO5E( 4 + NUMP0 )
      CALL NOSNAR(NARET,NPPOIN,IEX1,IEX2,NUMERO)
      NUMERO = IABS(NUMERO)
      IF ( NPNUM(NUMERO) .EQ. 0 ) THEN
         NOEW = NOEW + 1
         NPNUM(NUMERO) = NOEW
         NP2 = NOEW - NOE
         COOS(1,NP2) = 0.5 * ( COOE(1,NUMP0) + COOE(1,NUMP2) )
         COOS(2,NP2) = 0.5 * ( COOE(2,NUMP0) + COOE(2,NUMP2) )
         NPNEW2 = NOEW
         CALL AFFPRO(M,NO5E,NUMP2,NUMP1,NP2,COOS,COOE,NBFRON,NNFRON,
     +               NELEM,FONINT,FFRONT)
                                  ELSE
         NPNEW2 = NPNUM(NUMERO)
         NP2    = NPNEW2 - NOE
      END IF
      NO5S( 7 ) = NPNEW2
      NMAE      = NO5E( 2 )
      IF ( NMAE .EQ. 0 ) GO TO 4
C    LES REFERENCES  -----------
      INING = NO5E( 8 )
      IF ( INING .EQ. 2 ) GO TO 3
C    LES SOMMETS   -------------
      NO5S( 9 ) = NO5E( 8 + NUMP0 )
      NO5S( 10) = 0
      NO5S( 11) = 0
      GO TO 4
C    LES ARETES ET LES SOMMETS -
    3 CONTINUE
      NO5S( 9 ) = NO5E( 8 + NUMP0 )
      NO5S( 10) = 0
      NO5S( 11) = NO5E( 8 + NUMP2 )
      NO5S( 12) = NO5E( 11 + NUMP0 )
      NO5S( 13) = NO5E( 8 + NUMP0 )
      NO5S( 14) = NO5E( 8 + NUMP2 )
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
      NPOS(3) = 0
      CALL CARET3(3,NPOS,NO5S(5),NARET,NAMAJ,NPPOIN)
C
      ICOOR = 1
C
C    MISE A JOUR DU POINTEUR
C    -----------------------
   10 CONTINUE
      NPNOP5(2*NELEM - 1 ) = IA5S
      NPNOP5(2*NELEM)      = L5E
      IAS = L5E
      IA5S = IA5S + L5E
C    ---------------------------------------------------
C    -----       LE QUADRANGLE RESTANT             -----
C    ---------------------------------------------------
      NMAE = NO5E( 2 )
      IF ( NQUAD .EQ. 0 ) GO TO 20
C    QUADRANGLE  ---------
      NQUA = NQUA + 1
      NEW = NEW + 1
      NO5S( IAS + 1 ) = 4
      NO5S( IAS + 3 ) = NO5E( 3 )
      NO5S( IAS + 4 ) = 4
      NO5S( IAS + 5 ) = NPNEW1
      NO5S( IAS + 6 ) = NO5E( 4 + NUMP1 )
      NO5S( IAS + 7 ) = NO5E( 4 + NUMP2 )
      NO5S( IAS + 8 ) = NPNEW2
      IF ( NMAE .EQ. 0 ) GO TO 13
      IF ( INING .EQ. 2 ) GO TO 11
      NMAE  = NMAE + 1
      NO5S( IAS + 10) = 0
      NO5S( IAS + 11) = NO5E( 8 + NUMP1 )
      NO5S( IAS + 12) = NO5E( 8 + NUMP2 )
      NO5S( IAS + 13) = 0
      GO TO 12
   11 CONTINUE
      NMAE  = NMAE + 2
      NO5S( IAS + 10) = NO5E( 8 + NUMP0 )
      NO5S( IAS + 11) = NO5E( 8 + NUMP1 )
      NO5S( IAS + 12) = NO5E( 8 + NUMP2 )
      NO5S( IAS + 13) = 0
      NO5S( IAS + 14) = NO5E( 8 + NUMP0 )
      NO5S( IAS + 15) = NO5E( 11 + NUMP1 )
      NO5S( IAS + 16) = NO5E( 11 + NUMP2 )
      NO5S( IAS + 17) = NO5E( 8 + NUMP2 )
   12 CONTINUE
      NO5S( IAS + 9 )   = INING
   13 CONTINUE
      NO5S( IAS + 2 )   = NMAE
      L5S = NMAE + 8
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW )     = L5S
      IA5S = IA5S + L5S
      IF ( ICOOR .EQ. 1 ) THEN
         DO 6 J=1,2
            XY        = COOE(J,NUMP0)
            COOE(J,1) = XY
            COOE(J,2) = COOS(J,NP1)
            COOE(J,3) = COOS(J,NP2)
    6    CONTINUE
      END IF
      RETURN
C
C    2 TRIANGLES
C    -----------
   20 CONTINUE
      NTRI = NTRI + 2
C
C    CHOIX DE LA DIAGONALE
C    ---------------------
      DIST1 = ( COOE(1,NUMP1) - COOS(1,NP2) )**2 +
     +        ( COOE(2,NUMP1) - COOS(2,NP2) )**2
      DIST2 = ( COOE(1,NUMP2) - COOS(1,NP1) )**2 +
     +        ( COOE(2,NUMP2) - COOS(2,NP1) )**2
      ICHOIX = 0
      IF ( DIST2 .GT. DIST1 ) ICHOIX = 1
      IF ( ICOOR .EQ. 1 ) THEN
         DO 60 J=1,2
            XY        = COOE(J,NUMP0)
            COOE(J,1) = XY
            COOE(J,2) = COOS(J,NP1)
            COOE(J,3) = COOS(J,NP2)
   60    CONTINUE
      END IF
C
C    PREMIER TRIANGLE
C    ----------------
      IAS = L5E
      NEW = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),8)
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW )     = L5E
      IA5S = IA5S + L5E
      IF ( ICHOIX .EQ. 0 ) THEN
         NO5S( IAS + 5 ) = NPNEW1
         NO5S( IAS + 6 ) = NO5E( 4 + NUMP2 )
         NO5S( IAS + 7 ) = NPNEW2
         IF ( NMAE .EQ. 0 ) GO TO 22
         IF ( INING .EQ. 2 ) GO TO 21
         NO5S( IAS + 9 ) = 0
         NO5S( IAS + 10) = NO5E( 8 + NUMP2 )
         NO5S( IAS + 11) = 0
         GO TO 22
   21    CONTINUE
         NO5S( IAS + 9 ) = 0
         NO5S( IAS + 10) = NO5E( 8 + NUMP2 )
         NO5S( IAS + 11) = 0
         NO5S( IAS + 12) = NO5E( 8 + NUMP0 )
         NO5S( IAS + 13) = NO5E( 11 + NUMP2 )
         NO5S( IAS + 14) = NO5E( 8 + NUMP2 )
   22    CONTINUE
                           ELSE
         NO5S( IAS + 5 ) = NPNEW1
         NO5S( IAS + 6 ) = NO5E( 4 + NUMP1 )
         NO5S( IAS + 7 ) = NPNEW2
         IF ( NMAE .EQ. 0 ) GO TO 24
         IF ( INING .EQ. 2 ) GO TO 23
         NO5S( IAS + 9 ) = 0
         NO5S( IAS + 10) = NO5E( 8 + NUMP1 )
         NO5S( IAS + 11) = 0
         GO TO 24
   23    CONTINUE
         NO5S( IAS + 9 ) = NO5E( 8 + NUMP0 )
         NO5S( IAS + 10) = 0
         NO5S( IAS + 11) = 0
         NO5S( IAS + 12) = NO5E( 8 + NUMP0 )
         NO5S( IAS + 13) = NO5E( 11 + NUMP1 )
         NO5S( IAS + 14) = NO5E( 8 + NUMP2 )
   24    CONTINUE
      END IF
C
C    DEUXIEME TRIANGLE
C    -----------------
      IAS = IAS + L5E
      NEW = NEW + 1
      CALL TRTATA(NO5E,NO5S(IAS+1),8)
      NPNOP5(2*NEW - 1 ) = IA5S
      NPNOP5(2*NEW )     = L5E
      IA5S = IA5S + L5E
      IF ( ICHOIX .EQ. 0 ) THEN
         NO5S( IAS + 5 ) = NPNEW1
         NO5S( IAS + 6 ) = NO5E( 4 + NUMP1 )
         NO5S( IAS + 7 ) = NO5E( 4 + NUMP2 )
         IF ( NMAE .EQ. 0 ) GO TO 26
         IF ( INING .EQ. 2 ) GO TO 25
         NO5S( IAS + 9 ) = 0
         NO5S( IAS + 10) = NO5E( 8 + NUMP1 )
         NO5S( IAS + 11) = NO5E( 8 + NUMP2 )
         GO TO 26
   25    CONTINUE
         NO5S( IAS + 9 ) = NO5E( 8 + NUMP0 )
         NO5S( IAS + 10) = NO5E( 8 + NUMP1 )
         NO5S( IAS + 11) = 0
         NO5S( IAS + 12) = NO5E( 8 + NUMP0 )
         NO5S( IAS + 13) = NO5E( 11 + NUMP1 )
         NO5S( IAS + 14) = NO5E( 11 + NUMP2 )
   26    CONTINUE
                           ELSE
         NO5S( IAS + 5 ) = NO5E( 4 + NUMP1 )
         NO5S( IAS + 6 ) = NO5E( 4 + NUMP2 )
         NO5S( IAS + 7 ) = NPNEW2
         IF ( NMAE .EQ. 0 ) GO TO 28
         IF ( INING .EQ. 2 ) GO TO 27
         NO5S( IAS + 9 ) = NO5E( 8 + NUMP1 )
         NO5S( IAS + 10) = NO5E( 8 + NUMP2 )
         NO5S( IAS + 11) = 0
         GO TO 28
   27    CONTINUE
         NO5S( IAS + 9 ) = NO5E( 8 + NUMP1 )
         NO5S( IAS + 10) = NO5E( 8 + NUMP2 )
         NO5S( IAS + 11) = 0
         NO5S( IAS + 12) = NO5E( 11 + NUMP1 )
         NO5S( IAS + 13) = NO5E( 11 + NUMP2 )
         NO5S( IAS + 14) = NO5E( 8 + NUMP2 )
   28    CONTINUE
      END IF
      END
