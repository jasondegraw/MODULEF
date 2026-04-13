      SUBROUTINE BOUPOI(GEO4,GEO5,GEO6,PNTFAC)
C ======================================================================
C BUT: BOUGER LE POINT IPB DE LA FACE IFACB D'UN VECTEUR VB (3D)
C ======================================================================
C     A.GOLGOLAB INRIA NOV 1988
C ======================================================================
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
      REAL GEO6(3,*),COORP(3,20),XX(20),YY(20),ZZ(20)
      INTEGER GEO4(*),GEO5(3,*),PNTFAC(*),IBID(2),NONO(20),
     +NUAR(20),COULRF,C1,C2
      LOGICAL LSHRNK
C
      DO 1 I = 1 , 3
         GEO6(I,IPNB) = GEO6(I,IPNB) + VB(I)
    1 CONTINUE
C
C === DESSIN DE LA FACE ===
      IPF = PNTFAC(IFACB)
      IBID(1) = 0
      NBRAR = GEO4(IPF)
      IREF = GEO4(IPF+NBRAR+1)
C
C
      IOPT = IOPTRA(1)
      IOPTA = ABS(IOPT)
      LSHRNK = .FALSE.
      IF ( IOPTA.EQ.4 .OR. IOPTA.EQ.5 .OR. IOPTA.EQ.6 .OR.
     +     IOPTA.EQ.8 ) LSHRNK = .TRUE.
      IPE = IPF - 1
      CALL COORPF(IPE,GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
C
      CALL COORPO (NNO,NONO,GEO6,COORP)
C
      IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C
      DO 23 I = 1 , NNO
         XX(I) = COORP(1,I)
         YY(I) = COORP(2,I)
         ZZ(I) = COORP(3,I)
   23 CONTINUE
C
C
      IF ( LSHRNK ) GOTO 21
C
      IF ( NCOLOR .LE. 2 ) THEN
C
         IF ( IOPT .LT. 0 ) THEN
C            COULEUR DU FOND POUR LES ARETES
             IF ( REMPLI ) THEN
                C1 = 0
                C2 = 1
             ELSE
                C1 = 1
                C2 = 0
             ENDIF
C
         ELSE
            IF ( REMPLI ) THEN
               C1 = 0
               C2 = 0
             ELSE
               C1 = 1
               C2 = 1
            ENDIF
         ENDIF
         CALL SWAPI(C1,C2)
C
      ELSE
         IF ( IOPT .LT. 0 ) THEN
            IF ( REMPLI ) THEN
               C1 = COULRF(IREF)
               C2 = 0
            ELSE
               CALL THICK(.3)
               C1 = 0
               C2 = COULRF(IREF)
             ENDIF
          ELSE
             IF ( REMPLI ) THEN
                C1 = COULRF(IREF)
                C2 = C1
             ELSE
                CALL THICK(.3)
                C1 = 0
                C2 = COULRF(IREF)
             ENDIF
          ENDIF
       END IF
C
       GOTO 22
C
   21 CONTINUE
C     === SHRINK
      IF (NCOLOR .LE. 2) THEN
         IF ( REMPLI ) THEN
C           PAS LA COULEUR DU FOND POUR LES FACES
            C1 = 0
C           COULEUR DU FOND POUR LES ARETES
            C2 = 1
         ELSE
            C1 = 1
            C2 = 0
         ENDIF
         CALL SWAPI(C1,C2)
      ELSE
         IF ( REMPLI ) THEN
C           COULEUR FACE
            C1 = COULRF(IREF)
C           COULEUR DE L'ARETE
            C2 = COULRF(IREF + 5)
         ELSE
            C1 = 0
            C2 = COULRF(IREF)
         ENDIF
      END IF
C
   22 CONTINUE
C
      CALL POLY3F(XX,YY,ZZ,NNO,C1,C2,2)
C
      END
