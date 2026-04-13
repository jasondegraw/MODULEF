      SUBROUTINE CONARF(GEO2,GEO3,GEO4,GEO5,NAFF,NFFF,IBUG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE LES ARETES FRONTIERES PAR LES 2 FACES LA CONTENANT
C  ---
C  OUT : NAFF(I) = 0 OU K  : ARETE I INTERNE OU FRONTIERE
C  ---   NFFF(2,K) LES 2 FACES FRONTIERE DE L'ARETE I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT - INRIA - 1987
C  ...................................................................
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(3,*),NAFF(*),NFFF(2,*)
 1000 FORMAT(' %% WARNING CONARF : '/
     +    ' %% ARETE APPARTENANT A UN BORD DE LA SURFACE'/
     +    ' LE BORD : TROU, FACE INTERNE OU PROBLEME D''ORIENTATION'/
     +    ' %% ARETES AFFICHEES EN GRAS DANS TRNOXX')
C
      IMPRIM = IINFO('IMPRIMANTE')
C
C      NBS = GEO2(2)    OPTIMISEUR
      NBA = GEO2(3)
      NBF = GEO2(4)
      NBE = GEO2(5)
      K = 0
C      L = 0      OPTIM
      DO 20 I=1,NBA
C         L = L + 1     OPTIMISEUR
         IF ( GEO5(1,I) .LE. 0 ) THEN
            NAFF(I) = 0
         ELSE
            K = K + 1
            NAFF(I) = K
         END IF
   20 CONTINUE
      DO 30 I=1,2
         DO 30 J=1,K
         NFFF(I,J) = 0
   30 CONTINUE
      J    = 1
      IBUG = 0
      DO 100 JF=1,NBF
         JJ   = J + 1
         NBAF = GEO4(JJ)
         J = JJ + ABS(NBAF) + 2
         IF ( NBAF.LE.0 ) GOTO 100
         DO 60 IAF=1,NBAF
            KA = GEO4(JJ+IAF)
            IF ( KA .LE. 0 ) THEN
               KK = 2
               KA = - KA
            ELSE
               KK = 1
            END IF
            IF ( NFFF(KK,NAFF(KA)) .NE. 0 ) THEN
              IF ( NFFF(KK,NAFF(KA)) .EQ. - 1 ) GO TO 100
              IBUG = IBUG + 1
              IPFOLD = NFFF(KK,NAFF(KA))
C              I1    = IPFOLD    OPTIM
C              I2    = I1 + 2 + ABS(GEO4(I1+1))   OPTIMISEUR
              IPE   = 1
C              IENEW = 0    OPTIMISEUR
C              IEOLD = 0    OPTIMISEUR
              DO 50 I=1,NBE
C
C            DECODAGE DE LA FACE
C
                 NBFE =  GEO3(IPE) - 1000 *(GEO3(IPE) / 1000)
                 NBFE = NBFE - 10 * (NBFE / 10)
                 DO 40 II=1,NBFE
                    IPE = IPE + 1
                    IF ( ABS( GEO3(IPE) ) .EQ. JJ - 1 ) THEN
C                       IENEW = I     OPTIMISEUR
C                       ILNEW = II    OPTIMISEUR
                    ELSE IF ( ABS( GEO3(IPE) ) .EQ. IPFOLD ) THEN
C                       IEOLD = I    OPTIMISEUR
C                       ILOLD = II   OPTIMISEUR
                    END IF
   40            CONTINUE
                 IPE = IPE + 2
   50         CONTINUE
C              JFOLD = GEO4(I1)   OPTIMISEUR
C              IARET = ABS(KA)    OPTIMISEUR
              IF ( IBUG .EQ. 1 ) WRITE (IMPRIM,1000)
              NFFF(KK,NAFF(KA)) = - 1
           ELSE
              NFFF(KK,NAFF(KA)) = JJ - 1
           END IF
   60   CONTINUE
  100 CONTINUE
      END
