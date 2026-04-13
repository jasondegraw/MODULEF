      SUBROUTINE ACQARE(X,Y,NUARE,NREFAR,P1,P2,M)
C ======================================================================
C BUT : ACQUISITION D'UNE ARETE PAR POINTAGE ECRAN
C ======================================================================
C ENTREE :
C     X,Y : COORDONNEES DU POINTAGE DANS LE MASQUE DEFINIT PAR PRSPCT
C SORTIE:
C     NUARE : NUMERO DE L'ARETE
C     NREFAR: REFERENCE DE CETTE ARETE
C
C     NUARE = -1 SI POINT EXTERIEUR
C
C REMARQUE :
C     FONCTIONNE AVEC L'INTERACTIF
C     L'OBJET EST BIEN ENTENDU AFFICHE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA MAI 1988
C ======================================================================
C
      INTEGER M(*)
      REAL P1(3),P2(3)
C =========================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ===========================================
CC ****** GEOM
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,
     +                    NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,
     +                    NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,
     +                    NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,
     +                    NGEO7,IAGEO7,LGEO7
C
C
      NU = 1
      CALL COOR3D(X,Y,Z,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +   M(IAGEO6),M(IAGEO7),M(INAFF),M(IALSPO),NUFAC,IREFAC,NU,NBID,M)
C
      IF ( NUFAC .LT. 0 ) THEN
         NUARE = -1
         RETURN
      ENDIF
C
      CALL KELARE(X,Y,Z,M(IAGEO4),M(IAGEO5),M(IAGEO6),M(IAPNFA),NUFAC,
     +            NUARE,NREFAR,P1,P2)
C
      END
