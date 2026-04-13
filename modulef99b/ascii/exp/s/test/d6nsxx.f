      PROGRAM D6NSXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 6 :TEST MECANIQUE DES FLUIDES
C   ---------------------------    NAVIER STOKES DANS UNE CAVITE CARRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  S.D.E  NOPO DE NOM T6NOPO
C
C  S.D.S  UNE S.D B CONTENANT LA VITESSE  DE NOM T6VITE
C         -----------------------PRESSION------- T6PRES
C         -----------------------PRESSION  Q2 ------- T6PRQ2
C         UN FICHIER CONTENANT LA VITESSE DANS LA BASE A DIVERGENCE
C          NULLE DE LA DERNIERE ITERATION SERT POUR EFFECTUER UN
C          REDEMARRAGE
C
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 02  : RESOLUTION PAR APPEL DE NSQ2CA
C  ...................................................................
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      PARAMETER (LM = 260000)
      COMMON M(LM)
      CHARACTER*72 NOMNOP,NOMBVI,NOMBPR,NOMBQ2,NOMVI1
      DOUBLE PRECISION DM
      EQUIVALENCE (DM,M(1))
      EXTERNAL FX,FY
  100 FORMAT(70('*')/' BENCHMARK MODULEF NUMERO 6 :  ',/13X,
     +   'TEST DES EQUATIONS DE NAVIER STOKES DANS UNE CAVITE CARREE'
     +  /70('*')//36('*')/' GENERATION DU MAILLAGE'/36('*'))
  200 FORMAT(70('*')/' BENCHMARK MODULEF NUMBER 6 :'/13X,
     +   ' TEST OF NAVIER STOKE EQUATION IN A SQUARE CAVITY  ',
     +  /70('*')//36('*')/' MESH GENERATION '/36('*'))
      NOMNOP = 'T6NOPO'
      NOMBVI = 'T6VITE'
      NOMBPR = 'T6PRES'
      NOMBQ2 = 'T6PRQ2'
      NOMVI1 = 'T6REDE'
      IMPRE = 5
      CALL ESPION('D6NSXX')
      CALL INITIS(M,LM,5,0)
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IF (ILANG .EQ. 1) THEN
         WRITE(IMPRIM,200)
      ELSE
         WRITE(IMPRIM,100)
      ENDIF
      NINOPO = 0
      NFNOPO = 10
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMNOP,'OLD,UNFORMATTED',0)
      NIBVIT = 1
      NFBVIT = 26
      CALL TRUNIT(NFBVIT)
      CALL OUVRIS(NFBVIT,NOMBVI,'UNFORMATTED',0)
      NIBPRE = 2
      NFBPRE = 27
      CALL TRUNIT(NFBPRE)
      CALL OUVRIS(NFBPRE,NOMBPR,'UNFORMATTED',0)
      NFVIT1 = 28
      CALL TRUNIT(NFVIT1)
      CALL OUVRIS(NFVIT1,NOMVI1,'UNFORMATTED',0)
C
C    INITIALISATION PAR STOKES
C
      IOP    = -1
C
      ISAUVE = 20
      NBTEMP = 50
      DTEMPS = 0.15
      XNU    = 0.01
      EPSARR = 1.D-04
      ICP    = 1
C
C     CALCUL DES VITESSES ET DES PRESSIONS
C
      CALL NSQ2CA (M,M,NFNOPO,NINOPO,NFBVIT,NIBVIT,IOP,ISAUVE
     +                  ,NBTEMP,DTEMPS,XNU,EPSARR,FX,FY,ICP,
     +                   NFBPRE,NIBPRE,NITEV,NITER,NFVIT1)
C
C     TRADUCTION DES PRESSIONS STOCKEES EN Q2
C
      NIBPQ2 = 3
      NFBPQ2 = 28
      CALL TRUNIT(NFBPQ2)
      CALL OUVRIS(NFBPQ2,NOMBQ2,'UNFORMATTED',0)
      CALL PRP1Q2(M,M,NFNOPO,NINOPO,NFBPRE,NIBPRE,NFBPQ2,NIBPQ2,NITER)
      END
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION FUNCTION FX(X,Y,NREF)
C **********************************************************************
C   BUT : SOUS PROGRAMME UTILISATEUR DONNANT LA VITESSE SELON X SUR LE
C  -----  BORD DU DOMAINE DE LA CAVITE CARREE :
C         FONCTION PASSEE EN ARGUMENT DU MODULE NSQ2CA
C **********************************************************************
C   EN ENTREE
C         X,Y  : COORDONNEE DU POINT FRONTIERE
C         NREF : NUMERO DE REFERENCE DU POINT FRONTIERE
C   EN SORTIE
C         FX   = 0 SI NREF = 1
C              = 1 SI NREF = 2
C ......................................................................
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
 1000 FORMAT(' ** ERREUR FX: NUMERO DE REFERENCE ',I6,' INCONNUE !!!'/
     +   '   REVOIR LE MAILLAGE ')
 1001 FORMAT('** STOP FX : NUMBER OF REFERENCE ',I6,' UNKNOWN !!! '/
     +   '   TO REVISE THE MESH ')
      IF ( NREF .EQ. 1) THEN
         FX = 0
      ELSE IF (NREF .EQ. 2) THEN
         FX = 1
      ELSE
         IMPRIM = IINFO('I')
         ILANG  = IINFO('LANGUE')
         IF (ILANG .EQ. 1) THEN
            WRITE(IMPRIM,1001)
         ELSE
            WRITE(IMPRIM,1000)
         ENDIF
         STOP
      ENDIF
      END
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION FUNCTION FY(X,Y,NREF)
C **********************************************************************
C   BUT : SOUS PROGRAMME UTILISATEUR DONNANT LA VITESSE SELON X SUR LE
C  -----  BORD DU DOMAINE DE LA CAVITE CARREE :
C         FONCTION PASSEE EN ARGUMENT DU MODULE NSQ2CA
C **********************************************************************
C   EN ENTREE
C         X,Y  : COORDONNEE DU POINT FRONTIERE
C         NREF : NUMERO DE REFERENCE DU POINT FRONTIERE
C   EN SORTIE
C         FY   = 0
C ......................................................................
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
 1000 FORMAT(' ** ERREUR FY: NUMERO DE REFERENCE ',I6,' INCONNUE !!!'/
     +   '   REVOIR LE MAILLAGE ')
 1001 FORMAT('** STOP FX : NUMBER OF REFERENCE ',I6,' UNKNOWN !!! '/
     +   '   TO REVISE THE MESH ')
      IF ( NREF .EQ. 1 .OR. NREF .EQ. 2) THEN
         FY = 0
      ELSE
         IMPRIM = IINFO('I')
         ILANG  = IINFO('LANGUE')
         IF (ILANG .EQ. 1) THEN
            WRITE(IMPRIM,1001) NREF
         ELSE
            WRITE(IMPRIM,1000) NREF
         ENDIF
         STOP
      ENDIF
      END
