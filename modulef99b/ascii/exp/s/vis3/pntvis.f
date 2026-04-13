      LOGICAL FUNCTION PNTVIS(X,Y,Z,EPS)
C ======================================================================
C BUT : DIRE SI UN POINT EST VISIBLE APRES LA COUPE
C ======================================================================
C ENTREE :
C     X,Y,Z : COORDONNEES DU POINT
C     EPS : PETIT PARAMETRE D'ARRONDI : PEUT ETRE EGAL A 0.
C SORTIE :
C     PNTVIS = .TRUE. SI LE POINT EST PLACE DU BON COTE DU PLAN DE COUPE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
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
C
      SGN = EQCUT(1)*X + EQCUT(2)*Y + EQCUT(3)*Z + EQCUT(4)
      IF ( EPS .NE. 0. ) THEN
         IF ( ABS(SGN) .LE. EPS ) SGN = - FLOAT( SGNOBS )
      ENDIF
      ISGN = ISGNR(SGN)
      IF ( ISGN .EQ. 0 ) ISGN = -SGNOBS
      IF ( ISGN .EQ. SGNOBS ) THEN
C        === POINT PLACE DU MAUVAIS COTE ===
         PNTVIS = .FALSE.
         RETURN
C
      ELSE
C        === POINT PLACE DU BON COTE ===
         PNTVIS = .TRUE.
      ENDIF
C
      END
