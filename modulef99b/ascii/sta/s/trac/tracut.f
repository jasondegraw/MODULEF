      SUBROUTINE TRACUT(M,GEO2,GEO3,GEO4,GEO5,GEO6,LLSARC,CUTLST,
     +                  NUMFAC,NAFF,NAF1)
C ======================================================================
C BUT : DESSIN D'UNE COUPE ( REFEXX )
C ======================================================================
C ENTREE :
C     LES DEUX TABLEAUX LLSARC ET CUTLST SONT FABRIQUES PAR CUTCAR
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI-1988
C ======================================================================
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS,NAF1(*)
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
      INTEGER M(*)
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(3,*),LLSARC(*),NUMFAC(*),
     +        NAFF(*)
      REAL GEO6(3,*),CUTLST(3,*)
      LOGICAL LSHRNK,FACFRO,FACVIS,FACSUS,ALL
      INTEGER COULRF,C1,C2,NONO(20)
      DIMENSION XA1(20),YA1(20),ZA1(20),XA2(20),YA2(20),ZA2(20)
      REAL XFAC(20),YFAC(20),ZFAC(20)
C
      IOPT = IOPTRA(1)
      IOPTA = ABS(IOPT)
      NBFF = GEO2 (13)
      NBELEM = GEO2(5)
C
      IF ( EQCUT(0) .EQ. 3 ) GOTO 41
      ALL = MIXT
      IF ( EQCUT(0) .EQ. 2 ) ALL = .TRUE.
      CALL INIMSQ(1)
C === QUEL COTE CONSERVER
      SGN    = EQCUT(1)*OBSS(1) + EQCUT(2)*OBSS(2) +
     +         EQCUT(3)*OBSS(3) + EQCUT(4)
      SGNOBS = ISGNR(SGN)
      IF ( SGNOBS .EQ. 0 ) SGNOBS = 1
C
C === TRACE DE LA PEAU
      IF ( IOPTA .EQ. 4 .OR. IOPTA .EQ. 5 . OR. IOPTA .EQ. 6
     +     .OR. IOPTA .EQ. 8 ) THEN
         LSHRNK = .TRUE.
         ALL = .TRUE.
         IOPTA = IOPTA - 3
      ENDIF
C
      IF ( IOPTA .EQ. 3 ) THEN
         IDEP  = 1
         IARIV = NBFF
         IPAS  = 1
      ELSE
         IDEP  = NBFF
         IARIV = 1
         IPAS  = -1
      ENDIF
C     ==============================
      DO 38 I = IDEP , IARIV , IPAS
C            NARAT = 0     OOPTIM
C           ---   DESSIN DES FACES   ---
            IARET  = NUMFAC(I)
            IPF = IARET -1
            IF ( IOPTA.EQ.2 .OR. IOPTA.EQ.3 ) THEN
              CALL TSTFFV(IPF,GEO4,NAFF,FACFRO,FACVIS,FACSUS)
              IF ( FACFRO .AND. ALL ) GOTO 39
              IF ( IOPTA.EQ.2 ) THEN
                 IF ( .NOT. FACVIS ) GOTO 38
              ELSE
                 IF ( FACVIS .AND. .NOT.FACSUS ) GOTO 38
              ENDIF
            ENDIF
39          CONTINUE
            CALL SELFAC(ISELFA,GEO4,IARET,*38)
            CALL SELSD(ISELSD,M(IALSSD),GEO4(IARET-1),*38)
            NUMLOC = GEO4(IARET)
C           NUREF DE LA FACE
            NREFF = GEO4(IARET+NUMLOC+1)
            IF (NCOLOR.LE.8) THEN
C             CHOIX DU REMPLISSAGE DES FACES REMPLI = .TRUE. ON REMPLI
C               LES FACES AVEC UNE COULEUR AUTRE QUE CELLE DU FOND
C               IF REMPLI = .FALSE. ON UTILISE LA COULEUR DU FOND
C             DANS CE CAS ON AURA  LES ARETES COPLANAIRES
C              PAS LA COULEUR DU FOND POUR LES FACES
               IF ( IOPT .LT. 0 ) THEN
C                COULEUR DU FOND POUR LES ARETES
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 0
                  ELSE
                    C1 = 0
                    C2 = 1
                  ENDIF
               ELSE
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 1
                 ELSE
                    C1 = 0
                    C2 = 0
                 ENDIF
               ENDIF
            ELSE
               IF ( IOPT .LT. 0 ) THEN
                 IF ( REMPLI ) THEN
                    C1 = COULRF(NREFF)
                    C2 = 0
                 ELSE
                    C1 = 0
                    C2 = COULRF(-2)
                  ENDIF
               ELSE
                  IF ( REMPLI ) THEN
                    C1 = COULRF(NREFF)
                    C2 = C1
                  ELSE
                    C1 = 0
                    C2 = C1
                  ENDIF
               ENDIF
            END IF
C
            NARAT = 0
            IF ( LSHRNK ) NARAT = -1
            CALL FACCUT(IPF,GEO4,GEO5,GEO6,LLSARC,CUTLST,NAF1,
     +                  NPO,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +                  XA2,YA2,ZA2,NARAT,LSHRNK,*38)
C
           IFLAG = 2
            CALL POLY3F(XFAC,YFAC,ZFAC,NPO,C1,C2,IFLAG)
C
            DO 40 J= 1 , NARAT
               IF ( REMPLI ) THEN
                   CALL LIGH3( -1,-1,0 )
               ELSE
                   CALL LIGH3( -1,-1,COULRF(-2) )
               ENDIF
               CALL MOV3TO(XA1(J),YA1(J),ZA1(J))
               CALL LIN3TO(XA2(J),YA2(J),ZA2(J))
40          CONTINUE
C
C           ---   TRACE DES ARETES SUSPECTES   ---
C           ---   TRACE DES NUMEROS LIES AUX ARETES :
            DO 35 J = 1 , NUMLOC
               NARET =  ABS(GEO4(IARET+J))
               IF ( NAFF(NARET) .LT. 0 ) THEN
C                  --- EPAISSIR LES ARETES SUSPECTES :
C                  CALL THICK(1.5)
C                  I1 =  ABS(GEO5(1,NARET))       OPTIM
C                  I2 =  ABS(GEO5(2,NARET))       OPTIM
                  CALL LIGH3(-1,-1,C2)
C                  CALL MOV3TO(GEO6(1,I1),GEO6(2,I1),GEO6(3,I1))
C                  CALL LIN3TO(GEO6(1,I2),GEO6(2,I2),GEO6(3,I2))
C                  CALL THICK(.1)
               END IF
   35       CONTINUE
   38    CONTINUE
C
   41 CONTINUE
      IF ( EQCUT(0) .EQ. 1 .OR. EQCUT(0) .EQ. 3 ) THEN
         CALL MAICUT(GEO3,GEO4,LLSARC,CUTLST,NBELEM,.FALSE.,
     +               GEO5,GEO6,0,BID)
C                    ^--- LIGNE BIDON !
      ENDIF
      END
