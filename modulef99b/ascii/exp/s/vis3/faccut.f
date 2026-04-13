      SUBROUTINE FACCUT(IPF,GEO4,GEO5,GEO6,LLSARC,CUTLST,NAF1,
     +                  NPO,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +                  XA2,YA2,ZA2,NBARNC,LSHRNK,*)
C ======================================================================
C  BUT : DEFINITION DE LA FACETTE APRES UNE COUPE
C ======================================================================
C ENTREE :
C     IPF : POINTEUR DE LA FACETTE DANS GEO4
C     LLSARC ET CUTLST CONSTRUIT PAR CUTCAR
C     LSHRNK : .TRUE. SI SHRINK
C     NAF1 : TABLEAU DES ARETES NON COPLANAIRES
C     SI NBARNC = -1 --> ON NE CALCUL PAS LES ARETES NON COPLANAIRES
C SORTIE :
C     NPO : NOMBRE DE POINT DE LA FACETTE APRES LA COUPE
C     XFAC,YFAC,ZFAC  : COORDONNEES DES POINTS DE LA FACETTE
C     XA1,...,XA2 : COORDONNEES DES ARETES NON COPLANAIRES
C     NBARNC : NOMBRE D'ARETES NON COPLANAIRES
C     NONO : CONTIENT LE NUMERO DES NOEUDS
C            -1 SI C'EST PAS UN NOEUD
C RETURN 1 : SI LA FACETTE NE DOIT PAS ETRE TRACEE
C ======================================================================
C PROGRAMMEUR : A. GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER GEO4(*),GEO5(3,*),LLSARC(*),NAF1(*)
      INTEGER NPOI(20),NUAR(20),NUBON(20),NONO(20)
      REAL COORP(3,20),GEO6(3,*),XFAC(*),YFAC(*),CUTLST(3,*),
     +        ZFAC(*),XA1(*),XA2(*),YA1(*),YA2(*),ZA1(*),ZA2(*)
      LOGICAL LSHRNK,PNTVIS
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
C === EXTRAIRE LES NUMEROS DES POINTS DE LA FACETTE ===
      NBPOI = ABS(GEO4(IPF+1))
      DO 10 J=1,NBPOI
         NUAGLO = GEO4(IPF+J+1)
         NUAR(J) = ABS(NUAGLO)
         IF ( NUAGLO .GT. 0 ) THEN
            NPOI(J) = ABS(GEO5(1,NUAGLO))
         ELSE
            NPOI(J) = ABS(GEO5(2,-NUAGLO))
         ENDIF
10    CONTINUE
C === COORDONNEES DES POINTS ===
      CALL COORPO(NBPOI,NPOI,GEO6,COORP)
C
C === DE QUEL COTE SE TROUVE LA FACETTE ===
      NBBON = 0
      DO 1 I = 1 , NBPOI
         SGN  = EQCUT(1)*COORP(1,I) + EQCUT(2)*COORP(2,I) +
     +          EQCUT(3)*COORP(3,I) + EQCUT(4)
         ISGN = ISGNR(SGN)
         IF ( ISGN .EQ. 0 ) ISGN = -SGNOBS
         IF ( ISGN .EQ. SGNOBS ) THEN
C           === POINT PLACE DU MAUVAIS COTE ===
            CONTINUE
C
         ELSE
C           === POINT PLACE DU BON COTE ===
            NBBON = NBBON + 1
            NUBON(NBBON) = I
         ENDIF
    1 CONTINUE
C
C === DECISION :
      IF ( NBARNC .NE. -1 ) NBARNC = 0
      IF ( NBBON .EQ. 0 ) THEN
C        === FACETTE PLACEE DU MAUVAIS COTE ===
         RETURN 1
C
      ELSE IF ( NBBON .EQ. NBPOI ) THEN
C        === FACETTE ENTIEREMENT VISIBLE ===
         DO 2  I = 1 , NBPOI
            XFAC(I) = COORP(1,I)
            YFAC(I) = COORP(2,I)
            ZFAC(I) = COORP(3,I)
            NONO(I) = NPOI(I)
    2    CONTINUE
C
         NPO = NBPOI
C        === LES ARETES NON COPLANAIRES ===
         IF ( NBARNC .NE. -1 ) THEN
            DO 3 I = 1 ,NBPOI
               IF ( NAF1(NUAR(I)) .NE. 0 ) THEN
                  NP1 = ABS(GEO5(1,NUAR(I)))
                  NP2 = ABS(GEO5(2,NUAR(I)))
                  NBARNC = NBARNC + 1
                  XA1(NBARNC) = GEO6(1,NP1)
                  YA1(NBARNC) = GEO6(2,NP1)
                  ZA1(NBARNC) = GEO6(3,NP1)
                  XA2(NBARNC) = GEO6(1,NP2)
                  YA2(NBARNC) = GEO6(2,NP2)
                  ZA2(NBARNC) = GEO6(3,NP2)
               ENDIF
    3       CONTINUE
         ENDIF
C
      ELSE
C        === LA FACETTE EST COUPEE PAR LE PLAN DE COUPE ===
C        === PARCOURS DES ARETES ===
         NUP = 0
         IF ( NBARNC .NE. -1 ) NBARNC = 0
         DO 4 I = 1 , NBPOI
            NUMAR = NUAR(I)
C            NP1 = NPOI(I)   OPTIM
            J = I + 1
            IF ( J.EQ. NBPOI+1) THEN
               J = 1
            ENDIF
C            NP2 = NPOI(J)    OPTIM
            IICUT =  LLSARC(NUMAR)
            ICUT = ABS( IICUT )
C
            IF ( ICUT .EQ. 0 ) THEN
C              === ARETE NON COUPEE ==
               IF (PNTVIS(COORP(1,I),COORP(2,I),COORP(3,I),0.) )THEN
C                 === ARETE VISIBLE ===
                  IF ( NPOI(I) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,I)
                     YFAC(NUP) = COORP(2,I)
                     ZFAC(NUP) = COORP(3,I)
                     NONO(NUP) = NPOI(I)
                     NPOI(I) = -NPOI(I)
                  ENDIF
                  IF ( NPOI(J) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,J)
                     YFAC(NUP) = COORP(2,J)
                     ZFAC(NUP) = COORP(3,J)
                     NONO(NUP) = NPOI(J)
                     NPOI(J) = -NPOI(J)
                  ENDIF
                  IF ( NBARNC .NE. -1 ) THEN
                     IF ( NAF1(NUMAR) .GT. 0 ) THEN
                        NBARNC = NBARNC + 1
                        XA1(NBARNC) = XFAC(NUP-1)
                        YA1(NBARNC) = YFAC(NUP-1)
                        ZA1(NBARNC) = ZFAC(NUP-1)
                        XA2(NBARNC) = XFAC(NUP)
                        YA2(NBARNC) = YFAC(NUP)
                        ZA2(NBARNC) = ZFAC(NUP)
                     ENDIF
                  ENDIF
               ENDIF
C
            ELSE IF ( IICUT .LT. 0 ) THEN
C              === ARETE COUPEE PRES DE L'EXTREMITE ==
               XX = (COORP(1,I) + COORP(1,J)) / 2.
               YY = (COORP(2,I) + COORP(2,J)) / 2.
               ZZ = (COORP(3,I) + COORP(3,J)) / 2.
C
               IF ( PNTVIS(XX,YY,ZZ,0.) )THEN
C                 === ARETE VISIBLE ===
                  IF ( NPOI(I) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,I)
                     YFAC(NUP) = COORP(2,I)
                     ZFAC(NUP) = COORP(3,I)
                     NONO(NUP) = NPOI(I)
                     NPOI(I) = -NPOI(I)
                  ENDIF
                  IF ( NPOI(J) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,J)
                     YFAC(NUP) = COORP(2,J)
                     ZFAC(NUP) = COORP(3,J)
                     NONO(NUP) = NPOI(J)
                     NPOI(J) = -NPOI(J)
                  ENDIF
                  IF ( NBARNC .NE. -1 ) THEN
                     IF ( NAF1(NUMAR) .GT. 0 ) THEN
                        NBARNC = NBARNC + 1
                        XA1(NBARNC) = XFAC(NUP-1)
                        YA1(NBARNC) = YFAC(NUP-1)
                        ZA1(NBARNC) = ZFAC(NUP-1)
                        XA2(NBARNC) = XFAC(NUP)
                        YA2(NBARNC) = YFAC(NUP)
                        ZA2(NBARNC) = ZFAC(NUP)
                     ENDIF
                  ENDIF
               ENDIF
C
            ELSE
C              === ARETE COUPEE PAR LE PLAN DE COUPE ===
               IF (PNTVIS(COORP(1,I),COORP(2,I),COORP(3,I),0.) )THEN
C                 === LE POINT NP1 EST VISIBLE; NP2 PAS ===
                  IF ( NPOI(I) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,I)
                     YFAC(NUP) = COORP(2,I)
                     ZFAC(NUP) = COORP(3,I)
                     NONO(NUP) = NPOI(I)
                     NPOI(I) = -NPOI(I)
                  ENDIF
                  IF ( NPOI(J) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = CUTLST(1,ICUT)
                     YFAC(NUP) = CUTLST(2,ICUT)
                     ZFAC(NUP) = CUTLST(3,ICUT)
                     NONO(NUP) = -1
                  ENDIF
                  IF ( NBARNC .NE. -1 ) THEN
                     IF ( NAF1(NUMAR) .GT. 0 ) THEN
                        NBARNC = NBARNC + 1
                        XA1(NBARNC) = XFAC(NUP-1)
                        YA1(NBARNC) = YFAC(NUP-1)
                        ZA1(NBARNC) = ZFAC(NUP-1)
                        XA2(NBARNC) = XFAC(NUP)
                        YA2(NBARNC) = YFAC(NUP)
                        ZA2(NBARNC) = ZFAC(NUP)
                     ENDIF
                  ENDIF
               ELSE
C                 === LE POINT NP2 EST VISIBLE; NP1 PAS ===
                  IF ( NPOI(I) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = CUTLST(1,ICUT)
                     YFAC(NUP) = CUTLST(2,ICUT)
                     ZFAC(NUP) = CUTLST(3,ICUT)
                     NONO(NUP) = -1
                  ENDIF
                  IF ( NPOI(J) .GT. 0 ) THEN
                     NUP = NUP + 1
                     XFAC(NUP) = COORP(1,J)
                     YFAC(NUP) = COORP(2,J)
                     ZFAC(NUP) = COORP(3,J)
                     NONO(NUP) = NPOI(J)
                     NPOI(J) = -NPOI(J)
                  ENDIF
                  IF ( NBARNC .NE. -1 ) THEN
                     IF ( NAF1(NUMAR) .GT. 0 ) THEN
                        NBARNC = NBARNC + 1
                        XA1(NBARNC) = XFAC(NUP-1)
                        YA1(NBARNC) = YFAC(NUP-1)
                        ZA1(NBARNC) = ZFAC(NUP-1)
                        XA2(NBARNC) = XFAC(NUP)
                        YA2(NBARNC) = YFAC(NUP)
                        ZA2(NBARNC) = ZFAC(NUP)
                     ENDIF
                  ENDIF
               ENDIF
            ENDIF
    4    CONTINUE
C
         NPO = NUP
         IF ( NPO .LE. 2 ) THEN
            RETURN 1
         ELSE IF ( NPO .EQ. 5 .OR. NPO .EQ. 7 ) THEN
            XFAC(NPO+1) = XFAC(NPO)
            YFAC(NPO+1) = YFAC(NPO)
            ZFAC(NPO+1) = ZFAC(NPO)
            NONO(NPO+1) = NONO(NPO)
            XFAC(NPO) = (XFAC(NPO+1) + XFAC(NPO-1)) / 2.
            YFAC(NPO) = (YFAC(NPO+1) + YFAC(NPO-1)) / 2.
            ZFAC(NPO) = (ZFAC(NPO+1) + ZFAC(NPO-1)) / 2.
            NONO(NPO) = -1
            NPO = NPO + 1
         ENDIF
      ENDIF
C
      IF ( LSHRNK ) THEN
         DO 12 I = 1 , NPO
            COORP(1,I) = XFAC(I)
            COORP(2,I) = YFAC(I)
            COORP(3,I) = ZFAC(I)
   12    CONTINUE
         CALL COPOSH( NPO,COORP,3,SHRINK )
         DO 11 I = 1 , NPO
            XFAC(I) = COORP(1,I)
            YFAC(I) = COORP(2,I)
            ZFAC(I) = COORP(3,I)
   11    CONTINUE
      ENDIF
      END
