      SUBROUTINE TRGEGE(M,GEO2,GEO3,GEO4,IG4,GEO5,IG5,COOR4,COORB,GEO7,
     +                  IOPTRA,SHRINK,RAPORT,ISELFA,INDNOE,COORNO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE
C  ---
C      EN ENTREE :
C      ----------
C       CONANC : = .TRUE. ON RECONSTRUIT LES ARETES NON COPLANAIRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL. GEORGE  F. HECHT - INRIA - 1986
C  ...................................................................
      DIMENSION COOR4(*),COORB(*)
      EXTERNAL COULRF
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(*),GEO7(*),IOPTRA(8),PILE,
     +        COULRF
      DIMENSION M(*),OBSS(3),PVUU(3),ISELFA(*),COORNO(*)
      CHARACTER*4 OUINON
      LOGICAL FFAC,ALL,CONANC,REMPLI,ALL1
      LOGICAL FACFRO,FACVIS,FLAG,SOFTCO,TRANSP,LTRAC,EXIST,EXISTM
     + ,TDIST,LCUT,EXISTD,MIXT,TRACFL,LVIDE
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
      COMMON/ COMVI1 / INAF2,INAFI,IAMAIL,IALITY,IALIPO,II12(7)
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,ALL,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
 1004 FORMAT(' ** INFO TRGEGE : LA FRONTIERE EST CORRECTE')
 2004 FORMAT(' ** INFO TRGEGE : THE BOUNDARY IS ALRIGHT')
 1003 FORMAT(' ** WARNING TRGEGE : VOTRE OBJET N''EST PAS CORRECT ',
     +       ' ( TOPOLOGIE ) : '/
     +       ' ** SI C''EST L''OBJET FINAL :  ERREUR --> VERIFIER LE '/
     +       ' ** SINON : COMPLETEZ L''OBJET ')
 2003 FORMAT(' ** WARNING TRGEGE : YOUR OBJET IS NOT ALRIGHT ',
     +       ' ( TOPOLOGY ) : '/
     +       ' ** IF FINAL ONE : ERROR -->   CHECK IT '/
     +       ' ** IF NOT : COMPLETE IT ')
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('IMPRIMANTE')
C  ----------------------------------------------------------------
C  ------   DEFINITION DE LA FENETRE POUR DESSINER L'OBJET   ------
C  ----------------------------------------------------------------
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
      IF ( IOPT .EQ. 0 ) IOPT = IOPTRA(2)
      IF ( IOPT .GE. 4 .AND. IOPT .LT. 7 ) IOPT = - ( IOPT - 3 )
C
      NBS = GEO2(2)
      NBA = GEO2(3)
      NBF = GEO2(4)
      NBE = GEO2(5)
      NBAF = GEO2(12)
      LNFFF = 2 * NBAF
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
            IF (ILANG .EQ. 0) THEN
              WRITE(IMPRIM,1003)
            ELSE
              WRITE(IMPRIM,2003)
            END IF
         END IF
C        ---  TEST SEUL :
         IF ( IOPTRA(1) .EQ. 0  .AND.  IOPTRA(2) .EQ. 0 ) THEN
            IF (ILANG .EQ. 1) THEN
             WRITE(IMPRIM,1004)
            ELSE
              WRITE(IMPRIM,2004)
            END IF
             RETURN
         END IF
      END IF
      IF ( CONANC .OR. INAF2.EQ.0 ) THEN
         CALL READRE(1,'NAF2',INAF2,NBA,M,ISORT)
         CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAF2),NBA
     +               ,M(INFFF),COOR4,1)
         CONANC = .FALSE.
      ENDIF
C
      CALL INBCOL(NBCOLO)
      IF (ABS(IOPTRA(1)) .EQ. 4 .OR. ABS(IOPTRA(1)) .EQ.7 .OR.
     +    ABS(IOPTRA(1)). EQ. 8 .OR.ABS(IOPTRA(1)) .EQ .1) THEN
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
C
      IF ( IPEIN .EQ. 0 .OR. IOPTRA(1).EQ.1 ) THEN
         IOPTER = IOPT
      ELSE
         IOPTER = -2
      ENDIF
      CALL READRE(1,'NAFF',INAFF,NBA,M,ISORT)
      CALL DEFARV(OBSS,PVUU,GEO4,GEO5,M(INAFFE),M(INAFF),NBA,M(INFFF),
     +            COOR4,IOPTER)
C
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
      IENS = IEN
      IF ( KTRAC .NE. 0 ) IENS = 0
      ITY = IOPTRA(4)
C
      CALL READRE(1,'MARQ',IAPO,NBS,M,ISORT)
      DO 1 J=1,NBS
         M( IAPO + J - 1 ) = 1000000
    1 CONTINUE
      IF ( KTRAC .EQ. 1 ) THEN
         JOPT = IOPTRA(1)
         ALL1 = ALL
         IF (ISELFA(1) .NE. 0) ALL1 = .TRUE.
         CALL TRARET(JOPT,GEO3,NBE,GEO4,NBF,GEO5,M(INAFF),M(INAF2),NBA,
     +               COOR4,GEO7,IEN,ITY,
     +               M(IAPO),IPEIN,OBSS,M(IADIST),M(IADRES),ALL1,REMPLI,
     +               ISELFA,INDNOE,COORNO)
      END IF
C     ------   PEAU SEULE SHRINKEE :
      IF ( KTRAC .EQ. 2 ) THEN
         CALL TRARSH(IOPT,GEO4,NBF,GEO5,M(INAFF),NBA,COOR4,GEO7,SHRINK,
     +               IEN,ITY,IPEIN,OBSS,M(IADIST),M(IADRES),REMPLI)
      END IF
C     ------   PEAU DEFORMEE :
      IOPT = ABS( IOPTRA(2) )
      IF ( IOPT.EQ.1 .OR. IOPT.EQ.2 .OR. IOPT.EQ.3 .OR. IOPT.EQ.7 ) THEN
         KTRAC = 1
      ELSE IF ( IOPT.EQ.4 .OR. IOPT.EQ.5 .OR. IOPT.EQ.6
     +     .OR. IOPT.EQ.8 ) THEN
         KTRAC = 2
      ELSE
         KTRAC = 0
      END IF
      IOPT   = IOPTRA(2) 
      ITRAIT = IOPTRA(6)
      CALL DRAW3(ITRAIT)
      IF ( KTRAC .EQ. 1 ) THEN
         ALL1 = ALL
         IF (ISELFA(1) .NE. 0) ALL1 = .TRUE.
         CALL TRARET(IOPT,GEO3,NBE,GEO4,NBF,GEO5,M(INAFF),M(INAF2),NBA
     +               ,COORB,GEO7,IENS,ITY,
     +               M(IAPO),IPEIN,OBSS,M(IADIST),M(IADRES),ALL1,REMPLI,
     +               ISELFA,INDNOE,COORNO)
      END IF
C     ------   PEAU DEFORMEE SHRINKEES :
      IF ( KTRAC .EQ. 2 ) THEN
         CALL TRARSH(IOPT,GEO4,NBF,GEO5,M(INAFF),NBA,COORB,GEO7,SHRINK,
     +               IENS,ITY,IPEIN,OBSS,M(IADIST),M(IADRES),REMPLI)
      END IF
C
      IF ( IPEIN .EQ. 1 ) THEN
        CALL TUER('NDIS',M)
        CALL TUER('NADR',M)
      ENDIF
      CALL TUER('NAFF',M)
      CALL TUER('MARQ',M)
      CALL PULL
      CALL THICK(0.5)
C        COULEUR DES LIMITS
      CALL LIGH3(-12,-1,COULRF(-2))
      CALL LIMITS(0)
      CALL THICK(0.01)
      IF ( IELEG .EQ. 0 ) RETURN
      ILEG = 1
      CALL TRNOL3(GEO2,ILEG,IEN,IPEIN,IOPTRA,RAPORT)
      ILEG = 2
      IF ( IOPTRA(2) .NE. 0 ) ILEG = - 2
      CALL TRNOL3(GEO2,ILEG,IEN,IPEIN,IOPTRA,RAPORT)
      END
