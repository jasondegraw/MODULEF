      SUBROUTINE KELARE(X,Y,Z,GEO4,GEO5,GEO6,PNTFAC,NUFAC,NUARET,NREFAR
     +                  ,P1,P2)
C ======================================================================
C BUT : TROUVER L'ARETE LA PLUS PROCHE D'UN POINT
C ======================================================================
C ENTREE :
C     X,Y,Z : COORDONNEES DU POINT DANS LA FACETTE
C     GEO4,GEO5,GEO6
C     PNTFAC : POINTEUR DANS GEO4 DES FACETTES SUR NBRAR
C     NUFAC : NUMERO DE LA FACETTE CONTENANT LE POINT
C
C SORTIE:
C     NUARET : NUMERO DE L'ARETE
C     NREFAR: REFERENCE DE CETTE ARETE
C     P1 & P2 : COORDONNEES DES EXTREMITES
C
C
C REMARQUE :
C     APPELE DEPUIS ACQARE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA MAI 1988
C ======================================================================
C
      REAL P1(3),P2(3),PN(3),PP1(3),PP2(3),GEO6(3,*)
      INTEGER PNTFAC(*),GEO4(*),GEO5(3,*)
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
C
      IPF = PNTFAC(NUFAC)
      NBRAR = GEO4(IPF)
C
      PN(1) = X
      PN(2) = Y
      PN(3) = Z
      DIS = 999999.
C
      DO 1 I = 1 , NBRAR
         NARET = ABS(GEO4( IPF + I ))
         NP1 = ABS( GEO5(1,NARET) )
         NP2 = ABS (GEO5(2,NARET) )
C
         DO 2 J = 1 , 3
            PP1(J) = GEO6(J,NP1)
            PP2(J) = GEO6(J,NP2)
    2    CONTINUE
C
         IF ( DSPOSG(PN,PP1,PP2) .LT. DIS ) THEN
            DIS = DSPOSG(PN,PP1,PP2)
C
            DO 3 J = 1 , 3
               P1(J) = PP1(J)
               P2(J) = PP2(J)
    3       CONTINUE
C
            NREFAR = GEO5(3,NARET)
            NUARET = NARET
         ENDIF
    1 CONTINUE
      END
