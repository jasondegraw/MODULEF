      SUBROUTINE TRMC3T(M,GEO2,GEO3,GEO4,IG4,GEO5,IG5,GEO6,GEO7,
     +                  IOPTRA,NFB,NIB,SOL,VALEUR,INDIC,MAI2,MAIC,MAID,
     +                 MAIE,MAIL,NNO,A,NBELEM,SPECTR,
     +                 VALIMP,COLIMP,ISELFA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE
C  ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      SOL   : TABLEAU DES SOLUTIONS AUX NOEUDS SUIVANT L'OPTION
C      VALEUR: VALEUR DES ISOVALEURS
C      INDIC : OPTION POUR LES ISOVALEURS
C      NNO   : NOMBRE DE NOEUDS DU MAILLAGE
C      IACONO: ADRESSE DU TABLEAU DES COORDONNEES DES NOEUDS POUR
C              LE TRACE DES VITESSES
C      A     : EQUATION DU PLAN DE COUPE
C              A(0)=1 ==> ON FAIT UNE COUPE
C      NBELEM: NOMBRE D'ELEMENTSDU MAILLAGE
C      SPECTR: SPECTRE DE COULEURS POUR LES ISOVALEURS
C      VALIMP: TABLEAU DES VALEURS IMPOSEES POUR LES ISOVALEURS
C      COLIMP: TABLEAU DES COULEURS ASSOCIEES AUX VALEURS IMPOSEES
C      CONANC: .TRUE. ==> ON CONSTRUIT NAF2
C      EXIST : .FALSE. L'IMAGE A SUBIT UNE ROTATION / A LA PRECEDENTE
C      EXISTM: .FALSE. NOUVEAUX FICHIER DE MAILLAGE
C      SOFTCO: .TRUE. PASSAGE POUR SOFTCOPIE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL. GEORGE  F. HECHT  A.GOLGOLAB - INRIA - 1987
C  ...................................................................
      PARAMETER (MAXISO=200)
      DIMENSION GEO6(*),VALEUR(*),INDIC(*),VALIMP(10),A(0:4),ISELFA(*)
      DIMENSION MAI2(*),MAIC(*),MAID(*),MAIE(*),MAIL(*)
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(*),GEO7(*),IOPTRA(8),PILE,
     +OPTION,COL(MAXISO),SPECTR,COLIMP(0:10),COULRF,FLENBR
      DIMENSION M(*),OBSS(3),PVUU(3),NFB(10),NIB(10),SOL(*)
      CHARACTER*4 OUINON , TEXTE*40
      LOGICAL FFAC,FACFRO,FACVIS,FLAG,SOFTCO,TRANSP,LTRAC,EXIST,EXISTM
     + ,TDIST,ALL,CONANC,LCUT,EXISTD,MIXT,REMPLI,TRACFL,LVIDE
      EXTERNAL COULRF
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XXX(200),PILE(10),IDEP
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
      COMMON/ COMTRA /LONGTA(10),IFILL(30),IAFFF(10),IAAFF(10)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      COMMON/ COMVI1 / INAF1,INAFI,IAMAIL,IALITY,IALIPO,IACNB,IALACU,
     + IACUTA,NAC,INAFF,IOPPRE,IACONO
      COMMON/ COMOBS / OBSS
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
C
 1004 FORMAT(' ** INFO TRMC3T : LA FRONTIERE EST CORRECTE')
 2004 FORMAT(' ** INFO TRMC3T : THE BOUNDARY IS ALRIGHT')
 1003 FORMAT(' ** WARNING TRMC3T : VOTRE OBJET N''EST PAS CORRECT ',
     +       ' ( TOPOLOGIE ) : '/
     +       ' ** SI C''EST L''OBJET FINAL :  ERREUR --> VERIFIER LE '/
     +       ' ** SINON : COMPLETEZ L''OBJET ')
 2003 FORMAT(' ** WARNING TRMC3T : YOUR OBJET IS NOT ALRIGHT ',
     +       ' ( TOPOLOGY ) : '/
     +       ' ** IF FINAL ONE : ERROR -->   CHECK IT '/
     +       ' ** IF NOT : COMPLETE IT ')
 1005 FORMAT(' ** WARNING TRMC3T : LE PLAN DE COUPE PROPOSE NE COUPE '
     +,'PAS L''OBJET.')
 2005 FORMAT(' ** WARNING TRMC3T : THE GIVEN CUT PLAN DOSEN''T CUT ',
     +'THE OBJECT !')
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('IMPRIMANTE')
C
C   INITIALISATION DES VALEURS POUR  L'IMPRESSION
C   DES NOEUDS DANS TRARET
C AVEC MAIL -COOR 3D ON NE REPRESENTE PAS LES NOEUDS
C
      INDNOE = 0
      IADNOE = 1
C  ----------------------------------------------------------------
C  ------   DEFINITION DE LA FENETRE POUR DESSINER L'OBJET   ------
C  ----------------------------------------------------------------
C ------ INITIALISATION SELON LE TYPE DU TERMINAL
      CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
      CALL INBCOL(NBRCOL)
      OPTION = IOPTRA(8)
      IF ( NBRCOL .LT. 8 ) THEN
         OPTION = -1
      ENDIF
C
      IF ( IOPTRA(1) .EQ. -7 ) IOPTRA(1) = 7
C --- TRACE DE TOUT SI ALL = .TRUE. SINON FACE ORIENTEES OBSERVATEUR
      ALL = MIXT
      IF (ISELFA(1) .NE. 0) ALL = .TRUE.
C -----
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
C     ---   PETIT TRIEDRE :
      CALL FENTR2(XMIF(IFEN),XMIF(IFEN) + (XMAF(IFEN)-XMIF(IFEN))*.2 ,
     +            YMIF(IFEN),YMIF(IFEN) + (XMAF(IFEN)-XMIF(IFEN))*.2 )
      CALL CLIP3(.FALSE.,.FALSE.)
      CALL CLIP(.FALSE.)
      CALL THICK(0.01)
      IMA = PILE(NUMBER)
      ALFA = ALPHA(NUMBER,IMA)
      CALL PRSPCT(ALFA,ALFA)
      CALL NOPERS(.FALSE.)
      CALL PUSH
      IVERT = IVERTI(NUMBER,IMA)
      OBSS(1) = OBS(NUMBER,IMA,1)
      OBSS(2) = OBS(NUMBER,IMA,2)
      OBSS(3) = OBS(NUMBER,IMA,3)
      PVUU(1) = PVU(NUMBER,IMA,1)
      PVUU(2) = PVU(NUMBER,IMA,2)
      PVUU(3) = PVU(NUMBER,IMA,3)
      XLONG = SQRT( (PVUU(1)-OBSS(1))**2 + (PVUU(2)-OBSS(2))**2 +
     +              (PVUU(3)-OBSS(3))**2 )
      OBSS(1) = ( OBSS(1) - PVUU(1) ) / ( XLONG * SIN(ALFA) )
      OBSS(2) = ( OBSS(2) - PVUU(2) ) / ( XLONG * SIN(ALFA) )
      OBSS(3) = ( OBSS(3) - PVUU(3) ) / ( XLONG * SIN(ALFA) )
      CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),0.,0.,0.,IVERT)
      CALL PREPAR
      CALL TRIEDR
      CALL PULL
C
C ==== DESSIN DE L'OBJET =============================================
C
      CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
      DXF = XMAF(IFEN) - XMIF(IFEN)
      DYF = YMAF(IFEN) - YMIF(IFEN)
      IF ( DXF .LE. DYF ) THEN
         BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
      ELSE
         BET = ALFA
         ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
      END IF
      CALL THICK(0.01)
      OBSS(1) = OBS(NUMBER,IMA,1)
      OBSS(2) = OBS(NUMBER,IMA,2)
      OBSS(3) = OBS(NUMBER,IMA,3)
      CALL CLIP(.TRUE.)
      CALL CLIP3(.TRUE.,.TRUE.)
      CALL PRSPCT(ALFA,BET)
      CALL NOPERS(.FALSE.)
      D1 = DMIN(NUMBER,IMA)
      D2 = DMAX(NUMBER,IMA)
      CALL MASQU3(D1,D2)
      CALL PUSH
      CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),PVUU(1),PVUU(2),PVUU(3),
     +            IVERT)
      CALL PREPAR
C     --- OPTION DE TRACE :
      IOPT = IOPTRA(1)
      IF ( IOPT .EQ. 0 ) THEN
         IOPT2 = ABS(IOPTRA(2))
         IF ( IOPT2 .GT. 10 ) THEN
            IOPT = IOPT2/10
            IOPT = -(IOPT-3)
         ELSE
C           ***** C'EST PAS SUR !!!!
C            IOPT = IOPT2
             CONTINUE
         ENDIF
      ENDIF
      IF ( ABS(IOPT) .GE. 4 .AND. ABS(IOPT) .LT. 7 )  THEN
          IOPTR = - ( ABS(IOPT) - 3 )
      ELSE
          IOPTR = IOPT
      ENDIF
C
      NBS = GEO2(2)
      NBA = GEO2(3)
      NBF = GEO2(4)
      NBE = GEO2(5)
      NBAF = GEO2(12)
      NBFF = GEO2(13)
      LNFFF = 2 * NBAF
      IF ( IOPTRA(3) .NE. 0 ) THEN
         CALL DRW3TX( .15 , FLOAT(IVERT) , 1 )
         CALL READRE(1,'MARQ',IAPO,NBS,M,ISORT)
         DO 5 J=1,NBS
            M( IAPO + J - 1 ) = 1000000
    5    CONTINUE
      ELSE
         IAPO = 1
      ENDIF
      IF ( LONGTA(NUMBER) .GT. 0 ) THEN
         INAFFE = IAAFF(NUMBER)
         INFFF = IAFFF(NUMBER)
      ELSE
         LONGTA(NUMBER) = 1
         WRITE (OUINON,'(A3,I1)') 'AR3',NUMBER-1
         CALL READRE(1,OUINON,INAFFE,NBA,M,NSORT)
         IAAFF(NUMBER) = INAFFE
         WRITE (OUINON,'(A3,I1)') 'AF3',NUMBER-1
         CALL READRE(1,OUINON,INFFF,LNFFF,M,ISORT)
         IAFFF(NUMBER) = INFFF
         CALL CONARF(GEO2,GEO3,GEO4,GEO5,M(INAFFE),M(INFFF),IBUG)
C        ---   OBJET NON CORRECT :
         IF ( IBUG .NE. 0 ) THEN
            WRITE(IMPRIM,1003)
         END IF
C        ---  TEST SEUL :
         IF ( IOPTRA(1) .EQ. 0  .AND.  IOPTRA(2) .EQ. 0 ) THEN
             WRITE(IMPRIM,1004)
             RETURN
         END IF
      END IF
      IF ( CONANC .OR. INAF1.EQ.0 ) THEN
         CALL READRE(1,'NAF2',INAF1,NBA,M,ISORT)
         CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAF1),NBA
     +               ,M(INFFF),GEO6,1)
         CONANC = .FALSE.
      ENDIF
      IF ( .NOT.EXISTM )  THEN
         CALL READRE (1,'LIPO',IALIPO,NBF,M,ISORT)
         CALL COCARF(NBE,NBF,NBFF,GEO3,GEO4,GEO5,M(IALIPO))
         EXISTM = .TRUE.
      ENDIF
      IOPT2 = IOPTRA(2)
      IOPT = ABS( IOPTRA(1) )
      FLAG = .TRUE.
      LTRAC = .FALSE.
C     --- MAILLAGE TRACE SI ISOVALEURS
      IF ( IOPT2.EQ.21 .OR. IOPT2 .EQ.20 ) THEN
         IF ( A(0) .EQ. 0 ) THEN
            IF (IOPT.NE.2 .AND. IOPT.NE.3 .AND. IOPT.NE.5 .AND.
     +          IOPT.NE.6 .AND. IOPT.NE.8 .AND. IOPT.NE.4) THEN
               FLAG = .TRUE.
            ELSE
               FLAG = .FALSE.
               GOTO 3
            ENDIF
         ELSE
            FLAG = .TRUE.
         ENDIF
      ENDIF
C     --- MAILLAGE TRACE SI VITESSE
      IF ( ABS(IOPT2) .EQ. 3 ) THEN
         FLAG = .FALSE.
         IF( NBRCOL .LE. 2 ) REMPLI = .FALSE.
      ENDIF
      IF ( ABS(IOPT2) .NE. 3 ) THEN
         LTRAC = .FALSE.
      ELSE
         IF ( IOPT.EQ.0 .OR. IOPT.EQ.1 .OR. IOPT.EQ.7 ) THEN
             LTRAC = .TRUE.
         ELSE
             LTRAC = .FALSE.
         ENDIF
      ENDIF
      IF ( IOPT2 .EQ. -3 ) THEN
         I = ABS( IOPTRA(1))
         IF ( I.EQ.0 .OR. I.EQ.1 .OR. I.EQ.7 ) THEN
            TRANSP = .TRUE.
         ELSE
            TRANSP = .FALSE.
         ENDIF
      ELSE
         TRANSP = .TRUE.
         LTRAC = .TRUE.
      ENDIF
      CALL INBCOL(NBCOLO)
      IF (ABS(IOPTRA(1)) .EQ. 4 .OR. ABS(IOPTRA(1)) .EQ.7 .OR.
     +    ABS(IOPTRA(1)).EQ. 8 .OR.ABS(IOPTRA(1)) .EQ .1) THEN
         FFAC = .FALSE.
      ELSE
         CALL INQFAC(FFAC)
      ENDIF
      IF ( .NOT. LTRAC ) GOTO 3
      IF ( .NOT.FFAC .OR. ABS( IOPTRA(1)).EQ.1
     +.OR. ABS(IOPTRA(1)).EQ.4 ) THEN
         IOPTER = IOPTR
      ELSE
         IOPTER = -2
      ENDIF
      IF ( A(0) .EQ. 1 .AND. IOPTRA(2).NE.0 ) GOTO 55
      IF ( A(0).EQ.1 .AND. IOPTRA(2).EQ.0 ) GOTO 3
      IF ( .NOT. EXISTD ) THEN
         EXISTD = .TRUE.
         CALL READRE(1,'NAFF',INAFF,NBA,M,ISORT)
         CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFF),NBA,
     +               M(INFFF),GEO6,-2)
      ENDIF
      IF ( IOPTER.NE.IOPPRE ) THEN
         IOPPRE = IOPTER
         IF ( IOPPRE .NE. -2 ) THEN
            CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
            CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,IOPTER)
         ELSE
            INAFI = INAFF
         ENDIF
      ENDIF
      IEN =  0
      ITY = IOPTRA(4)
C
    3 CONTINUE
      IF ( FFAC ) THEN
         IPEIN = 1
         NBFF = GEO2(13)
         CALL READRE(1,'NDIS',IADIST,NBFF,M,NSORT)
         CALL READRE(1,'NADR',IADRES,NBFF,M,NSORT)
      ELSE
         IPEIN = 0
         IADIST = 1
         IADRES = 1
      END IF
      IF ( IOPT.EQ.4 .OR. IOPT.EQ.1 .OR. IOPT.EQ.7 .OR. IOPT.EQ.8 )
     +     IPEIN = 0
      IF ( A(0).EQ.1 .AND. IOPTRA(2).EQ.0 ) THEN
C        === COUPE DU MAILLAGE =================
C
         N = 3*( NBA + 1 )
C        --- TRACE DU MAILLAGE INITIAL EN FIL DE FER
         IOPT = ABS( IOPTRA(1) )
         IF ( IOPT .NE. 4 ) THEN
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAF1)
     +                  ,M(INAF1),NBA,GEO6,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +                  ISELFA,INDNOE,M(IADNOE))
         ELSE
            IF ( IOPPRE .NE. -1 ) THEN
               IOPPRE = -1
               CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
               CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,IOPPRE)
            ENDIF
               CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFI),NBA,GEO6,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
C        --- REMARQUE : LE '+1' EST UNE PLACE DE RESERVE QUI SERA
C            UTILE DANS TRCOUP
C        --- DEFINIR LES INTERSECTIONS
         IF ( .NOT. LCUT ) THEN
            LCUT = .TRUE.
            CALL READRE(1,'LACU',IALACU,NBA+1,M,ISORT)
            CALL READRE(2,'CUTA',IACUTA,N,M,ISORT)
            NBP1 = NBA+1
            CALL CUTCAR(GEO5,GEO6,GEO6(1),A,NBP1,3,NAC,M(IALACU),
     +                  M(IACUTA))
            IF ( NAC .LT. 3 ) THEN
               IF ( ILANG .EQ. 0 ) THEN
                  WRITE ( IMPRIM , 1005 )
               ELSE
                  WRITE ( IMPRIM , 2005 )
               ENDIF
               A(0) = 0
               CALL TUER('LACU',M)
               CALL TUER('CUTA',M)
               GOTO 2
            ENDIF
C           ---- AJUSTAGE DE LA TAILLE DU TABLEAU
            NACT = NAC*3 + 3
            CALL READRE(2,'CUTA',IACUTA,NACT,M,ISORT)
         ENDIF
C        ---- DESSIN DE LA COUPE
         CALL MAICUT(GEO3,GEO4,M(IALACU),M(IACUTA),
     +               NBELEM,SOFTCO,GEO5,GEO6,0,FBIDON)
C        --- RETRACAGE DES ARETES VISIBLES
         IF ( IOPT .NE. 4 ) THEN
            IOPPRE = 2
            CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
            CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,2)
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAFI)
     +                  ,M(INAF1),NBA,GEO6,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +                  ISELFA,INDNOE,M(IADNOE))
         ELSE
            CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFF),NBA,GEO6,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
         IEN = 0
         GOTO 2
      ENDIF
C     ==== FIN POUR LA COUPE ====
C     ------   PEAU SEULE :
      ITRAIT = IOPTRA(5)
      CALL DRAW3(ITRAIT)
      IOPT = ABS( IOPTRA(1) )
      IF ( IOPT.EQ.1 .OR. IOPT.EQ.2 .OR. IOPT.EQ.3 .OR. IOPT.EQ.7 ) THEN
         KTRAC = 1
      ELSE IF ( IOPT.EQ.4 .OR. IOPT.EQ.5 .OR. IOPT.EQ.6
     +     .OR. IOPT.EQ.8 ) THEN
         KTRAC = 2
      ELSE
         KTRAC = 0
      END IF
C
      IEN = IOPTRA(3)
C
      IF ( KTRAC.EQ.1 .AND.( FLAG .OR. LTRAC ) ) THEN
         IOP = IOPTRA(1)
         IF ( A(0) .EQ. 1 ) THEN
            IOP =  ABS(IOPTRA(1))/IOPTRA(1)
            IPEIN = 0
         ENDIF
         CALL TRARET(IOP,GEO3,NBE,GEO4,NBF,GEO5,M(INAFI)
     +               ,M(INAF1),NBA,GEO6,GEO7,IEN,ITY,
     +               M(IAPO),IPEIN,OBSS,M(IADIST),M(IADRES),ALL,REMPLI
     +               ,ISELFA,INDNOE,M(IADNOE))
      END IF
C     ------   PEAU SEULE SHRINKEE :
      IF ( KTRAC.EQ.2 .AND.( FLAG .OR. LTRAC ) )  THEN
          IF ( A(0) .EQ. 1 ) THEN
            IOPT =  ABS(IOPTRA(1))/IOPTRA(1) * 4
            IPEIN = 0
         ENDIF
         CALL TRARSH(IOPT,GEO4,NBF,GEO5,M(INAFI),NBA,GEO6,GEO7,SHRINK,
     +               IEN,ITY,IPEIN,OBSS,M(IADIST),M(IADRES),REMPLI)
      END IF
   55 IOPTR1 = ABS(IOPTRA(2))
      IF ( IOPTR1 .GE. 10 ) IOPTR1=IOPTR1/10
      GOTO ( 2 , 100 , 200 , 300 , 400  ) IOPTR1+1
C === CAS DE TRACE D'ISOVALEURS ======================================
  200 CONTINUE
C ------ VALEUR DES COURBES DES ISOVALEURS
      CALL CALISO(IEQUI,NEQUI,OPTION,VALEUR,VALMAX,VALMIN,VMIN,
     +               VMAX,VAL2)
      CALL INIISO(COL,SPECTR,COLIMP,VALIMP,VALEUR,ITEST)
      IF ( ITEST .EQ. 1 ) THEN
         SPECTR = -1000
         RETURN
      ENDIF
      NBF = GEO2(4)
      IOPT2 = IOPTRA(2)
      NUM = IOPTRA(7)
      IF ( NUM .EQ. 1 ) THEN
         CALL DRW3TX( .15 , FLOAT(IVERT) , 1 )
         CALL READRE(1,'MARQ',IAPO,NEQUI,M,ISORT)
         DO 205 J=1,NEQUI
            M( IAPO + J - 1 ) = 0
  205    CONTINUE
      ELSE
         IAPO = 1
      ENDIF
      IF ( IOPT2 .EQ. 21 ) GOTO 210
C     --- DEFINITION DES ARETES INTERESSANTES POUR L'OPTION
C     -- TOUTES LES ARETES DES FACES VISIBLES
      IF ( .NOT.EXISTD ) THEN
         EXISTD = .TRUE.
         CALL READRE(1,'NAFF',INAFF,NBA,M,ISORT)
         CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFF),NBA,
     +               M(INFFF),GEO6,-2 )
      ENDIF
      IF ( A(0) .EQ. 1 ) THEN
C        ==== CAS D'UNE COUPE ====
         IEN = 0
         N = 4*( NBA + 1 )
C        --- TRACE DU MAILLAGE INITIAL EN FIL DE FER
         IF ( IOPT .NE. 4 ) THEN
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAF1)
     +                  ,M(INAF1),NBA,GEO6,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +                  ISELFA,INDNOE,M(IADNOE))
         ELSE
            IF ( IOPPRE .NE. -1 ) THEN
               IOPPRE = -1
               CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
               CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,IOPPRE)
            ENDIF
               CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFI),NBA,GEO6,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
C        --- REMARQUE : LE '+1' EST UNE PLACE DE RESERVE QUI SERA
C            UTILE DANS DRWCUT
C        --- DEFINIR LES INTERSECTIONS
         IF ( .NOT. LCUT ) THEN
            LCUT = .TRUE.
            CALL READRE(1,'LACU',IALACU,NBA+1,M,ISORT)
            CALL READRE(2,'CUTA',IACUTA,N,M,ISORT)
            CALL CUTCAR(GEO5,GEO6,SOL,A,NBA+1,4,NAC,M(IALACU),M(IACUTA))
            IF ( NAC .LT. 3 ) THEN
               IF ( ILANG .EQ. 0 ) THEN
                  WRITE ( IMPRIM , 1005 )
               ELSE
                  WRITE ( IMPRIM , 2005 )
               ENDIF
               A(0) = 0
               CALL TUER('LACU',M)
               CALL TUER('CUTA',M)
               GOTO 2
            ENDIF
C           ---- AJUSTAGE DE LA TAILLE DU TABLEAU
            NACT = NAC*4 + 4
            CALL READRE(2,'CUTA',IACUTA,NACT,M,ISORT)
         ENDIF
C        ---- DESSIN DE LA COUPE
         CALL DRWCUT(GEO3,GEO4,M(IALACU),M(IACUTA),NAC+1,VALEUR,NEQUI,
     +               NBELEM,NBA+1,COL,ITRAIT,IOPTRA,M(IAPO),
     +               SOFTCO,VMAX)
C        --- RETRACAGE DES ARETES VISIBLES
      IOPPRE = 2
         IF ( IOPT .NE. 4 ) THEN
            IOPPRE = 2
            CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
            CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,2)
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAFI)
     +                  ,M(INAF1),NBA,GEO6,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI
     +                  ,ISELFA,INDNOE,M(IADNOE))
         ELSE
            CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFF),NBA,GEO6,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
         IEN = 0
         GOTO 2
      ENDIF
C     ====== FIN POUR LA COUPE ===
      NUM = IOPTRA(7)
      NBFF = GEO2(13)
      NBF = GEO2(4)
      IF ( .NOT.EXIST ) THEN
         CALL READRE(1,'NDIS',IADIST,NBFF,M,NSORT)
         CALL READRE(1,'NADR',IADRES,NBFF,M,NSORT)
         CALL DISTCG(NBF,GEO4,GEO5,GEO6,OBSS,M(IADIST),M(IADRES) )
      ELSE IF ( OPTION .EQ. 0 ) THEN
         IALITY = 1
         IADRES = 1
      ENDIF
  210 CONTINUE
      IF ( .NOT.EXISTM ) THEN
         CALL READRE (1,'LIPO',IALIPO,NBF,M,ISORT)
      ENDIF
      IF ( IOPTRA(2) .EQ. 21 ) THEN
         NBFAC = GEO2(4)
         CALL READRE(3,'TRFA',IATRFA,NBFAC,M,ISORT)
      ENDIF
      CALL TRMC3I (M,GEO2,GEO3,GEO4,GEO5,GEO6,M(INAFF),VALEUR,INDIC,
     +             SOL,NUM,IAPO,IOPTRA,
     +             M(IADRES),M(INAF1),M(IALIPO),M(IATRFA),OPTION,COL)
C     --- AFFICHAGE DES POINTAGES MANUELS
      IF ( IEQUI .EQ. 3 ) VALEUR(2)=VAL2
C     MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
      CALL INQFNT(XMI,XMA,YMI,YMA)
      CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
      DO 220 I = 1 , FLENBR
         X = COOFLE(1,I)
         Y = COOFLE(2,I)
         Z = COOFLE(3,I)
         CALL ENCOD(DBLE(COOFLE(5,I)),1.D-5,TEXTE,LONG)
         INDICE = NINT(COOFLE(6,I))
         ICOL =COULRF(INDICE)
         IF (INDICE .EQ. 0) ICOL =0
         CALL LIGH3( -1 ,-1 , ICOL )
         CALL TXT3D(TEXTE,LONG,X,Y,Z)
  220 CONTINUE
      GOTO 2
C =======  CAS DE LA REPRESENTATION DES VITESSES ======================
  300 CONTINUE
      IOPT1 = ABS( IOPTRA(1) )
      IOPT2 = ABS(IOPTRA(2))
      NBF = GEO2(4)
      NBFF = GEO2(13)
      IF ( A(0) .EQ. 1 ) THEN
C        --- CAS D'UNE COUPE
C        --- TRACE DU MAILLAGE INITIAL EN FIL DE FER
         IF ( IOPT .NE. 4 ) THEN
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAF1)
     +                  ,M(INAF1),NBA,GEO6,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI
     +                  ,ISELFA,INDNOE,M(IADNOE))
         ELSE
            IF ( IOPPRE .NE. -1 ) THEN
               IOPPRE = -1
               CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
               CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),GEO6,IOPPRE)
            ENDIF
               CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFI),NBA,GEO6,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
         CALL VITCUT(GEO5,GEO6,SOL,A,NBA)
         IEN = 0
         GOTO 2
      ENDIF
      IF ( IOPT1 .EQ. 7 ) GOTO 310
C     --- DEFINITION DES ARETES INTERESSANTES POUR L'OPTION
      IF ( .NOT.EXISTD ) THEN
        EXISTD = .TRUE.
        CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
        CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +              M(INFFF),GEO6,-2 )
      ENDIF
      IF ( .NOT.EXIST ) THEN
         CALL READRE(1,'NDIS',IADIST,NBFF,M,NSORT)
         CALL READRE(1,'NADR',IADRES,NBFF,M,NSORT)
         CALL DISTCG(NBF,GEO4,GEO5,GEO6,OBSS,M(IADIST),M(IADRES) )
      ELSE IF ( OPTION .EQ. 0 ) THEN
         IADRES = 1
      ENDIF
  310 CONTINUE
      IF ( .NOT.EXISTM ) THEN
         CALL READRE (1,'LIPO',IALIPO,NBF,M,ISORT)
      ENDIF
      IF ( TRANSP ) THEN
         CALL READRE(3,'TRTN',IATRTN,NNO,M,ISORT)
      ELSE
         IATRTN = 1
      ENDIF
      ITRAIT=IOPTRA(6)
      IOPT1 = IOPTRA(1)
      CALL TRMC3V (M,GEO2,GEO3,GEO4,GEO5,GEO6,M(INAFF),M(IACONO),
     +             SOL,IOPT1,IOPT2,NNO,M(IADRES),M(INAF1),M(IALIPO),
     +             ITRAIT,TRANSP,M(IATRTN),OPTION)
      CALL TUER ( 'TRTN',M )
C     --- DESSIN DES FLECHES INTRODUITE MANUELLEMENT
      CALL LIGH3(-1,-1,COULRF(-2))
      DO 320 FL = 1 , FLENBR
         L = NINT( FL )
         CALL FLECH3( COOFLE(1,L),COOFLE(2,L),COOFLE(3,L),
     +                COOFLE(4,L),COOFLE(5,L),COOFLE(6,L),IFLEC)
  320 CONTINUE
      GOTO 2
C =======  CAS D'UNE COUPE ============================================
  400 CONTINUE
         PRINT *,' %% ERREUR TRMC3T : LES COUPES NE SONT PAS ENCORE
     + INTEGREES DANS CE MODULE.'
         STOP
C =======  CAS DE LA DEFORMEE =========================================
  100 CONTINUE
      IF ( IOPTRA(2) .EQ. -17 ) IOPTRA(2)=17
      IF ( A(0).EQ.1 ) THEN
C        === COUPE DE LA DEFORMEE ================
C
         N = 3*( NBA + 1 )
C        --- TRACE DU MAILLAGE INITIAL EN FIL DE FER
         IF ( IOPT .NE. 4 ) THEN
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAF1)
     +                  ,M(INAF1),NBA,SOL,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +                   ISELFA,INDNOE,M(IADNOE))
         ELSE
            IF ( IOPPRE .NE. -1 ) THEN
               IOPPRE = -1
               CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
               CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),SOL,IOPPRE)
            ENDIF
               CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFI),NBA,SOL,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
C        --- REMARQUE : LE '+1' EST UNE PLACE DE RESERVE QUI SERA
C            UTILE DANS TRCOUP
C        --- DEFINIR LES INTERSECTIONS
         IF ( .NOT. LCUT ) THEN
            LCUT = .TRUE.
            CALL READRE(1,'LACU',IALACU,NBA+1,M,ISORT)
            CALL READRE(2,'CUTA',IACUTA,N,M,ISORT)
            NBP1 = NBA+1
            CALL CUTCAR(GEO5,SOL,GEO6(1),A,NBP1,3,NAC,M(IALACU),
     +                  M(IACUTA))
            IF ( NAC .LT. 3 ) THEN
               IF ( ILANG .EQ. 0 ) THEN
                  WRITE ( IMPRIM , 1005 )
               ELSE
                  WRITE ( IMPRIM , 2005 )
               ENDIF
               A(0) = 0
               CALL TUER('LACU',M)
               CALL TUER('CUTA',M)
               IEN = 0
               GOTO 2
            ENDIF
C           ---- AJUSTAGE DE LA TAILLE DU TABLEAU
            NACT = NAC*3 + 3
            CALL READRE(2,'CUTA',IACUTA,NACT,M,ISORT)
         ENDIF
C        ---- DESSIN DE LA COUPE
         CALL MAICUT(GEO3,GEO4,M(IALACU),M(IACUTA),
     +               NBELEM,SOFTCO,GEO5,GEO6,0,FBIDON)
C        --- RETRACAGE DES ARETES VISIBLES
      IOPPRE = 2
          IF ( IOPT .NE. 4 ) THEN
            IOPPRE = 2
            CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
            CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +                  M(INFFF),SOL,2)
            CALL TRARET(1,GEO3,NBE,GEO4,NBF,GEO5,M(INAFI)
     +                  ,M(INAF1),NBA,SOL,GEO7,IEN,0,
     +                  M(IAPO),0,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +                  ISELFA,INDNOE,M(IADNOE))
         ELSE
            CALL TRARSH(4,GEO4,NBF,GEO5,M(INAFF),NBA,SOL,GEO7,
     +                  SHRINK,0,0,0,OBSS,M(IADIST),M(IADRES)
     +                  ,REMPLI)
         END IF
         IEN = 0
         GOTO 2
      ENDIF
C     ==== FIN POUR LA COUPE ====
      IF ( IOPTRA(2) .GT. 0 ) THEN
         IOPTD = IOPTRA(2)-10
      ELSE
         IOPTD = IOPTRA(2)+10
      ENDIF
      IF ( ABS(IOPTD) .GE. 4 .AND. ABS(IOPTD) .LT. 7 )  THEN
          IOPTRD = - ( ABS(IOPTD) - 3 )
      ELSE
          IOPTRD = IOPTD
      ENDIF
      IF ( IOPTD .EQ. 0 ) GOTO 2
      IOPTA = ABS( IOPTD )
      IF (IOPTA.EQ.1 .OR.IOPTA.EQ.2 .OR.IOPTA.EQ.3 .OR.IOPTA.EQ.7) THEN
         KTRAC = 1
      ELSE IF ( IOPTA.EQ.4 .OR. IOPTA.EQ.5 .OR. IOPTA.EQ.6
     +     .OR. IOPTA.EQ.8 ) THEN
         KTRAC = 2
      ELSE
         KTRAC = 0
      END IF
      IF (ABS(IOPTD) .EQ. 4 .OR. ABS(IOPTD) .EQ.7 .OR.
     +    ABS(IOPTD).EQ. 8 .OR.ABS(IOPTD) .EQ .1) THEN
         FFAC = .FALSE.
      ELSE
         CALL INQFAC(FFAC)
      ENDIF
      IF ( FFAC ) THEN
         IPEIN = 1
         NBFF = GEO2(13)
         CALL READRE(1,'NDIS',IADIST,NBFF,M,NSORT)
         CALL READRE(1,'NADR',IADRES,NBFF,M,NSORT)
      ELSE
         IPEIN = 0
         IADIST = 1
         IADRES = 1
      END IF
      IF ( .NOT.FFAC .OR. ABS( IOPTD ).EQ.1
     +   .OR. ABS( IOPTD ).EQ.4 ) THEN
         IOPTER = IOPTRD
      ELSE
         IOPTER = -2
      ENDIF
      IOPPRE = 100
      IF ( IOPTD .NE. 1 ) THEN
         CALL READRE(1,'NAFI',INAFI,NBA,M,ISORT)
         CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFI),NBA,
     +               M(INFFF),SOL,IOPTER)
      ELSE
         INAFI = INAF1
      ENDIF
      JOPT = ABS(IOPTD)
      IF ( JOPT.EQ.4 .OR. JOPT.EQ.1 .OR. JOPT.EQ.7 .OR. JOPT.EQ.8 )
     +     IPEIN = 0
      ITRAIT = IOPTRA(6)
      CALL DRAW3(ITRAIT)
      IF ( KTRAC .EQ. 1 ) THEN
         CALL TRARET(IOPTD,GEO3,NBE,GEO4,NBF,GEO5,M(INAFI),M(INAF1)
     +               ,NBA,SOL,GEO7,IEN,0,
     +               M(IAPO),IPEIN,OBSS,M(IADIST),M(IADRES),ALL,REMPLI,
     +               ISELFA,INDNOE,M(IADNOE))
      END IF
C     ------   PEAU DEFORMEE SHRINKEES :
      IF ( KTRAC .EQ. 2 ) THEN
         CALL TRARSH(IOPTD,GEO4,NBF,GEO5,M(INAFI),NBA,SOL,GEO7,SHRINK,
     +               0,0,IPEIN,OBSS,M(IADIST),M(IADRES),REMPLI)
      END IF
C
    2 IF ( IPEIN .EQ. 1 ) THEN
        CALL TUER('NDIS',M)
        CALL TUER('NADR',M)
      ENDIF
      CALL TUER('MARQ',M)
      CALL TUER('TRFA',M)
      CALL PULL
      CALL THICK(0.5)
C        COULEUR DES LIMITS
      CALL LIGH3(-12,-1,COULRF(-2))
      CALL LIMITS(0)
      CALL THICK(0.01)
      IF ( IELEG .EQ. 0 ) RETURN
      ILEG = 1
      CALL LEGMC3(GEO2,ILEG,IEN,IPEIN,IOPTRA,COL,VALEUR,NBELEM)
      ILEG = 2
      IF ( IOPTRA(2) .NE. 0 ) ILEG = - 2
      CALL LEGMC3(GEO2,ILEG,IEN,IPEIN,IOPTRA,COL,VALEUR,NBELEM)
      END
