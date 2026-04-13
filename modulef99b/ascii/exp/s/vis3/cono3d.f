      SUBROUTINE CONO3D(X,Y,Z,NUPNT,NUFAC,IREFPN,M)
C ======================================================================
C BUT : RETORNER LES COORDONNEES ET INFORMATION DU NOEUD LE PLUS PROCHE
C       DU POINT CLIQUE SUR L'ECRAN
C ======================================================================
C ENTREE : RIEN
C SORTIE : X , Y , Z  = COORDONNEES DU POINT
C          NUPNT : NUMERO DU POINT
C          NUARE : NUMEROS DE 2 DES ARETES CONTENANT LE POINT
C          NUFAC : NUMERO DE L'UNE DES FACETTES CONTENANT LE POINT
C                 = -1 SI POINT EXTERIEUR
C                   -2 SI PAS DE NOEUD A PROXIMITE
C          IREFPN : REFERENCE DU POINT
C ======================================================================
C
C
      INTEGER M(*)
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
      NUPNT = 0
      CALL COOR3D(X,Y,Z,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +            M(IAGEO6),M(IAGEO7),M(INAFF),M(IALSPO),NUFAC,IREFAC,
     +            NUPNT,IREFPN,M)
C
      END
