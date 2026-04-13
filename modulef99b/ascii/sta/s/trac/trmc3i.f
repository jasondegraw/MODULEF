      SUBROUTINE TRMC3I (M,GEO2,GEO3,GEO4,GEO5,GEO6,NAFF,VALEUR,INDIC,
     +SOL,NUM,IAPO,IOPTRA,NUMFAC,NAF2,LISTPO,TRTFAC,OPTION,COL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : TRACER DES ISOVALEURS SUR LA PEAU D'UN OBJET 3D
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C    NAFF  : TABLEAU DES ARETES VISIBLES (VOIR DEFARV)
C    VALEUR,INDIC : VALEUR ET OPTION POUR LES ISOVALEURS
C    SOL   : SOLUTION POUR LE CAS DE CHARGE ET LE DEGRE DE
C                       LIBERTE CHOISIS , INITIALISE DANS CHARB4
C    NUM   : OPTION DE TRACE DE NUMERO
C    NUMFAC: TABLEAU DES ELEMENTS ORDONNES SELON LEUR DISTANCE
C    NAF2  : TABLEAU DES ARETES NON COPLANAIRES
C    TRTFAC: TABLEAU DE TRAVAIL
C    OPTION: OPTION DE MACHINE ( EFFACEMENT SELECTIF OU PAS )
C    COL   : TABLE DE COULEURS POUR LES ISOVALEURS ( V. INISO3 )
C    SOFTCO: .TRUE. SI SOFTCOPIE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA-JUILLET 1987
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NAFF(*),VALEUR(*),INDIC(*),SOL(*),NUMFAC(*),NAF2(*)
      DIMENSION GEO6(*)
      DIMENSION LISTPO(*)
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(*),IOPTRA(*)
      INTEGER OPTION,COL(*)
      LOGICAL FACFRO,FACVIS,LCOPNP,SOFTCO,TRTFAC(*),LSHRNK,EXIST
     +,EXISTM,VIS,VISI,FACSUS,CONANC,LCUT,FFAC,MIXT,TRACFL,REMPLI,LVIDE
C
      COMMON/CTRQNO/NUMNO,NUMB,NIMAIL(10),NFCOOR(10),NICOOR(10),NFB(10),
     +NIB(10),NOPXXX(8),NFICBE
      COMMON/COMCHA/IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +VALMIN,VALMAX,RETC(3),VMIN,VMAX
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
C
  100 FORMAT(' %% ERREUR TRMC3I : LE POINTEUR DE LA FACE NUMGLO ='
     +      ,I5,' N''A PAS ETE RETROUVE DANS LISTPO.')
C
      IMPRIM = IINFO('I')
      IOPT1 = IOPTRA(1)
      IOPT2 = IOPTRA(2)
      ITRAIT = IOPTRA(6)
      MTRAIT = IOPTRA(5)
C     ---- DETERMINATION DU TYPE DE TRACE REMPLISSAGE OU AU TRAIT
C        *  OPTION DEMANDEE :
C          IOPTD = -1  ==> AU TRAIT COULEUR FIXE
C          IOPTD = 0  ==> AU TRAIT COULEUR
C          IOPTD = 1  ==> REMPLISSAGE
C        *  OPTION EFFECTIVEMENT AFFECTEE
C          NOPT = -1  ==> AU TRAIT  , PAS D'EFFACEMENT
C          NOPT = 0  ==> AU TRAIT COULEUR , PAS D'EFFACEMENT
C          NOPT = 1  ==> REMPLISSAGE
C          NOPT = -2  ==> AU TRAIT COULEUR AVEC  D'EFFACEMENT
C          NOPT = -3 ==> AU TRAIT AVEC EFFACEMENT
C
      IOPTD = IOPTRA(8)
      CALL INQFAC(FFAC)
      CALL INBCOL(NBCOL)
      IF ( .NOT. FFAC .OR.  IOPT2 .EQ. 21 ) THEN
        IF (IOPTD .LE. 0) THEN
          NOPT = IOPTD
        ELSE
          NOPT = 0
        ENDIF
      ELSE
        IF ( ABS(IOPT1).EQ.1 .OR. ABS(IOPT1).EQ.4 .OR.
     +       ABS(IOPT1).EQ.7 ) THEN
          IF (IOPTD .LE. 0) THEN
            NOPT = IOPTD
          ELSE
            NOPT = 0
          ENDIF
        ELSE
           IF ( IOPTD .LE. 0 ) THEN
              NOPT = IOPTD -2
           ELSE
              IF ( NBCOL .LE. 2 ) THEN
                 NOPT = -3
              ELSE
                 NOPT = 1
              ENDIF
           ENDIF
        ENDIF
      ENDIF
      NBVOL = GEO2(5)
      NBFF  = GEO2(13)
      NBF   = GEO2(4)
      IF ( NBCOL.LE.2)  THEN
         IOPTER = 0
      ELSE
         IOPTER = 1
      ENDIF
C ----- CONSTRUCTION DE POINTEUR LE CAS ECHEANT
      IF ( .NOT.EXISTM )  THEN
         CALL COCARF(NBVOL,NBF,NBFF,GEO3,GEO4,GEO5,LISTPO)
         EXISTM = .TRUE.
      ENDIF
      IAGEO3=1
C ----- OPTION DE SHRINK
      IOPT = ABS(IOPT1)
      IF ( IOPT.EQ.4 .OR. IOPT.EQ.5 .OR. IOPT.EQ.6 .OR. IOPT.EQ.8 )THEN
         LSHRNK = .TRUE.
      ELSE
         LSHRNK = .FALSE.
      ENDIF
C ---- PLAN ISOVALEUR
      IF ( IOPT2 .EQ. 21 ) GOTO 200
C ---- TRIE DE LISTPO SELON LA DISTANCE A L'OBSERVATEUR
      IF ( .NOT.EXIST ) THEN
         EXIST = .TRUE.
         DO 4 I = 1 ,NBFF
            IPFN = NUMFAC(I)
            DO 5 J = I , NBFF
               IPFG = LISTPO(J)
               IF ( IPFN .EQ. IPFG ) THEN
                  IF ( I .NE. J ) THEN
                     CALL SWAPI ( LISTPO(I),LISTPO(J) )
                     GOTO 4
                  ENDIF
                  GOTO 4
               ENDIF
    5       CONTINUE
            WRITE(IMPRIM,100) GEO4( IPFN -1 )
            CALL ARRET(1)
    4    CONTINUE
      ENDIF
C ---- SENS DE PARCOURS DES TABLEAU
      IF ( IOPT.EQ.2 .OR. IOPT.EQ.1 .OR. IOPT.EQ.5 .OR. IOPT.EQ.4
     + .OR. IOPT.EQ.7 .OR. IOPT.EQ.8 ) THEN
         IDEP = NBFF
         IARIV = 1
         IPAS = -1
      ELSE
         IDEP = 1
         IARIV = NBFF
         IPAS = 1
      ENDIF
C ---- APPEL DU TRACE FACE PAR FACE
      VIS  = .FALSE.
      VISI = .TRUE.
      IF ( IOPT.EQ.1 .OR. IOPT.EQ.4 .OR. IOPT.EQ.7 .OR. IOPT.EQ.8 )
     +                                                       VIS=.TRUE.
      IF ( IOPT.EQ.3 .OR. IOPT.EQ.6 ) VISI = .FALSE.
      DO 10 I = IDEP , IARIV , IPAS
         IPF = LISTPO(I)
         IPF = IPF - 1
         IF ( VIS .OR. MIXT ) THEN
           FACSUS = .FALSE.
           GOTO 11
         ENDIF
         CALL TSTFFV( IPF, GEO4 , NAFF , FACFRO , FACVIS , FACSUS )
         IF ( FACVIS .AND. VISI ) GOTO 11
         IF ( .NOT.FACVIS .AND. .NOT.VISI ) GOTO 11
         GOTO 10
   11    CONTINUE
         CALL TRIS3D (M,IPF,VALEUR,VMAX,GEO4,GEO5,
     +                GEO6,SOL,M(IAPO),NUM,
     +                COL,IOPTER,IOPT1,NAF2,ITRAIT,MTRAIT,
     +                FACSUS,LSHRNK,NOPT,SOFTCO)
   10 CONTINUE
      RETURN
C
C ===== OPTION DE TRACE D'UN PLAN ISOVALEUR DANS UN VOLUME
  200 NBFAC = GEO2(4)
      FACSUS = .FALSE.
      DO 201 I= 1,NBFAC
         TRTFAC(I) = .TRUE.
  201 CONTINUE
      DO 300 I=1,NBVOL
         NBFE = GEO3(IAGEO3)
         DO 20 JA=IAGEO3+1,IAGEO3+NBFE
            IPF = ABS( GEO3(JA) )
            NUMGLO = GEO4(IPF)
            IF ( TRTFAC(NUMGLO) ) THEN
               TRTFAC(NUMGLO) = .FALSE.
               CALL TRIS3D (M,IPF,VALEUR,VMAX,GEO4,GEO5,
     +                      GEO6,SOL,M(IAPO)
     +                      ,NUM,COL,IOPTER,IOPT1,NAF2,
     +                      ITRAIT,MTRAIT,FACSUS,LSHRNK,0,SOFTCO)
            ENDIF
   20    CONTINUE
         IAGEO3 = IAGEO3+NBFE+2
  300 CONTINUE
      END
