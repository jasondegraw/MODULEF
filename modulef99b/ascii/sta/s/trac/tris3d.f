      SUBROUTINE TRIS3D (M,IPE,VALEUR,VMAX,GEO4,GEO5,GEO6,SOL,IMARQ,NUM,
     +COL,OPTTER,IOPT1,NAF2,ITRAIT,MTRAIT,FACSUS,LSHRNK,IOPT,SOFTCO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : TRACER DES ISOVALEURS SUR UNE FACE SELECTIONNEE D'UN ELEMENT
C         D'UN MAILLAGE 3D.
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      IPE   : POINTEUR DANS GEO4 DE LA FACE CONSIDEREE
C      VALEUR: TABLEAU DES VALEURS DES ISOVALEURS
C      SOL   : SOLUTION EXTRAITE DE B4 CORRESPONDANT AU CAS DE CHARGE
C              ET AU DEGRE DE LIBERTE CONSIDERE
C      NUM   : OPTION DE TRACE DE NUMERO
C      COL   : TABLE DE COULEURS DES ISOVALEURS
C      OPTTER: OPTION DE MACHINE (NOIR ET BLANC (0), OU COULEUR (1))
C      IOPT1 : IOPTRA(1)
C      NAF2  : TABLEAU DES ARETES NON COPLANAIRES
C      ITRAIT: TYPE DE TRAIT POUR LES ISOVALEURS
C      MTRAIT: TYPE DETRAIT POUR LE MAILLAGE
C      FACSUS: .TRUE. SI LA VISIBILITE DE LA FACETTE EST SUSPECTE
C      LSHRNK: .TRUE. SI ON FAIT UN SHRINK
C      IMARQ : TABLEAU DE TRAVAIL
C      IOPT  : OPTION DE REMPLISSAGE DES ISO
C              =  0  ==> AU TRAIT COULEUR SANS EFFACEMENT DE L'ARRIERE P
C              =  1  ==> REMPLISSAGE
C              = -1  ==> AU TRAIT SANS EFFACEMENT DE L'ARRIERE PLAN
C              = -2  ==> AU TRAIT COULEUR SANS EFFACEMENT
C              = -3 ==> AU TRAIT SANS EFFACEMENT
C      SOFTCO: .TRUE. SI ON FAIT UN SOFTCOPIE
C
C  REMARQUE :
C  --------
C      LA SD 'GEOM' EST CONSTRUIT A PARTIR DES NUMEROS DES NOEUDS
C      DONC DANS UNE INTERPOLATION OU LES NOEUDS ET LES POINTS NE
C      COINCIDENT PAS LES NUMEROS DES POINTS DANS GEOM SERONT LES
C      NUMEROS DES NOEUDS
C      CEPENDANT LES POINTS DOIVENT OBLIGATOIREMENT ETRE DES NOEUDS
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA-JUILLET 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION VALEUR(*),COORP(3,20)
     +,NONO(20),NUAR(20),NAF2(*),N(8),IMARQ(*)
      INTEGER GEO4(*),GEO5(*),OPTION,OPTTER
      REAL GEO6(*),SOL(*),SOLL(100),XX(100),YY(100),ZZ(100),X(8),Y(8),
     +Z(8)
      LOGICAL SOFTCO,LSHRNK,FOND,FACSUS,CONTRA
      COMMON/ COMCHA /IBID(2),IEQUI,NEQUI,IBIDON(6),SHRINK,RBIDON(4)
C     COULEURS DES ISO
      INTEGER COL(*),COULRF
      EXTERNAL COULRF
      NSUP = IINFO('GRAND') * .1
      FOND = .FALSE.
      OPTION = IOPT
      IF (OPTION .EQ. -2) OPTION = 0
      IF (OPTION .EQ. -3) OPTION = -1
      IOPT1A = ABS( IOPT1 )
      CONTRA = .TRUE.
      IF ( IOPT1A.EQ.1 .OR. IOPT1A.EQ.7 ) CONTRA = .FALSE.
C
C ----- NUMERO DES NOEUDS ET DES POINTS , COORDONNEES ,TRIANGULATION...
      CALL COORPF(ABS(IPE),GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
      CALL COORPO (NNO,NONO,GEO6,COORP)
      IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
      IF ( SOL(NONO(1)) .GT. NSUP ) THEN
         FOND = .TRUE.
         GOTO 50
      ENDIF
      CALL RANPQ3 (NCGF,NNO,NONO,NNO,NONO,COORP,SOL,XX,YY,ZZ,
     +             SOLL,NTRIP1)
      IF ( FACSUS ) CALL ORDTRA(XX,YY,ZZ,SOLL,NTRIP1)
C ------ INITIALISATION SELON L'ELEMENT
      IF ( (IOPT1 .LT. 0 .OR. LSHRNK .OR. IOPT.LT. -1)
     +      .AND. CONTRA  ) THEN
         IF ( NNO.EQ.3 .OR. NNO.EQ.4 ) THEN
            DO 1 I = 1 , NNO
               N(I) = I
    1       CONTINUE
         ELSE IF ( NNO .EQ. 6 ) THEN
            N(1) = 1
            N(2) = 4
            N(3) = 2
            N(4) = 5
            N(5) = 3
            N(6) = 6
         ELSE IF ( NNO .EQ. 8 ) THEN
            N(1) = 1
            N(2) = 5
            N(3) = 2
            N(4) = 6
            N(5) = 3
            N(6) = 7
            N(7) = 4
            N(8) = 8
         ENDIF
         IF ( IOPT .LT. -1 ) THEN
            DO 2  I = 1 , NNO
               X(I) = COORP( 1 , N(I) )
               Y(I) = COORP( 2 , N(I) )
               Z(I) = COORP( 3 , N(I) )
    2       CONTINUE
            IF ( IOPT1 .LT. 0  .OR.  LSHRNK ) THEN
               IC = COULRF(-2)
            ELSE
               IC = 0
            ENDIF
            CALL DRAW3(MTRAIT)
            CALL POLY3F(X,Y,Z,NNO,0,IC,2)
         ENDIF
      ENDIF
C ------ TRACE -----
      IAD=1
      DO 20 I=1,NTRIP1
         CALL COLIS3 (XX(IAD),YY(IAD),ZZ(IAD),SOLL(IAD),VALEUR(1),
     +                COL,NEQUI,ITRAIT,OPTION,IMARQ,NUM,VMAX)
         IAD = IAD+3
   20 CONTINUE
   50 CONTINUE
C ====== TRACE DE CONTOUR SUIVANT L'OPTION
      IF ( .NOT. CONTRA ) RETURN
      IF ( IOPT .LT. -1 ) GOTO 100
      IF ( IOPT1 .LT. 0 .OR. LSHRNK ) THEN
C       ---- ON TRACE LE CONTOUR DU MAILLAGE
         IF ( OPTTER.EQ.0 .OR. IOPT1A.EQ.4 ) THEN
            ICOL = 1
         ELSE
            ICOL = 0
         ENDIF
         IF ( IEQUI .EQ. 1 ) THEN
            CALL LIGH3(-1,-1,ICOL)
            IF ( SOFTCO .OR. FOND ) CALL LIGH3(-1,-1,COULRF(-2))
         ELSE
            CALL LIGH3(-1,-1,COULRF(-2))
         ENDIF
         CALL THICK(0.01)
         CALL DRAW3(MTRAIT)
         CALL MOV3TO( COORP(1,1),COORP(2,1),COORP(3,1) )
         DO 200 I=2,NNO
            CALL LIN3TO( COORP(1,N(I)),COORP(2,N(I)),COORP(3,N(I)) )
  200    CONTINUE
         CALL LIN3TO( COORP(1,1),COORP(2,1),COORP(3,1) )
       ENDIF
C      --- TRACE DES ARETES NON COPLANAIRES
  100  CONTINUE
       IF ( IOPT1.NE.2 .AND. IOPT1.NE.3 ) RETURN
       DO 30 I=1,NNO
          IF ( NAF2(NUAR(I)) .NE. 0 ) THEN
             IAG5 = 3*NUAR(I) - 2
             NS1 = GEO5( IAG5 )
             NS2 = GEO5( IAG5+1 )
             X1 = GEO6( 3*NS1 - 2 )
             Y1 = GEO6( 3*NS1 - 1 )
             Z1 = GEO6( 3*NS1 )
             X2 = GEO6( 3*NS2 - 2 )
             Y2 = GEO6( 3*NS2 - 1 )
             Z2 = GEO6( 3*NS2 )
             IF ( IEQUI .EQ. 1 .AND. IOPT.GT.-1 ) THEN
                CALL LIGH3(-1,-1,0)
             ELSE
                CALL LIGH3(-1,-1,COULRF(-2))
             ENDIF
             IF ( SOFTCO .OR. FOND ) CALL LIGH3(-1,-1,COULRF(-2))
             CALL THICK(0.3)
             CALL DRAW3(MTRAIT)
             CALL MOV3TO(X1,Y1,Z1)
             CALL LIN3TO(X2,Y2,Z2)
          ENDIF
   30  CONTINUE
      END
