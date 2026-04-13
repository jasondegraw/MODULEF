      SUBROUTINE CALCU(M,NDIM,RR,E1,NDSD,NOSUB,NNOD,NPOIN,NGAUSS,NOE,NE,
     +                 U,PU,JLOGU,ICODE,MAT4G,MAT5G,DMAT6G,MAT4U,MAT5U,
     +                 DMAT6U,IMOD,COOR,NCLRL,LATER,IBDC5,BDC6,DETC,
     +                 PHI,NU,POID,FGRAD,IPRES,F,G,ART,
     +                 R1AUX,R2AUX,R3AUX,ZAUX,GAUX,NFREPR,
     +                 NFAUX,FCOMPO,DERID1,IEAXI,NDIME,NFMATR,NIMATR,
     +                 NFBA,NIB,FONPRE,PRESS,FONDIR,DIRECT)
C *******************************************************************
C CE S.P EST APPELE PAR GDEFIN
C ..................................................................
      INTEGER M(*)
      DOUBLE PRECISION ART,DELT,DETC,DMAT6U,UX,EPSICH,
     +                 PENAL,BDC6,E1,E2,ENERG,F,G,
     +                 PU,R1AUX,R3AUX,RO,RR,SURF,
     +                 TPI,U,DERID1,PMX1,PMX2,
     +                 R2AUX,GAUX,ZAUX,CTES,EI3,PHI,ERROR,TOL,
     +                 ECAM,ECAMAX,ECER,DMAT6G,DLAM,FF,DX,DXX,PRESS,
     +                 FF9,DX9,DXX9
      DIMENSION U(NOE,NDIM),JLOGU(NOE,NDIM),MAT4U(*),MAT5U(*),TPI(9),
     +          DMAT6U(*),PU(NOE,NDIM),MAT4G(*),MAT5G(*),DMAT6G(*),
     +         BDC6(*),COOR(NDIME,*),POID(NGAUSS),FGRAD(NGAUSS,NNOD,*),
     +          DETC(NPOIN,*),PHI(NPOIN,NNOD,NDIM,*),NU(NNOD,*),
     +          F(NPOIN,NDIM*NDIM,*),G(NPOIN,NDIM,*),UX(9),IPRES(*),
     +          ART(NPOIN,NDIM*NDIM,*),IBDC5(*),DX(3),DXX(3,3),
     +          R1AUX(*),R2AUX(*),R3AUX(*),ZAUX(*),GAUX(*),
     +          E1(NDSD),E2(24),NOSUB(NE),LATER(*),DLAM(3),FF(3),
     +          FF9(9),DX9(8),DXX9(8,8),X(3)
      DIMENSION NFREPR(*)
      COMMON /COMPOR/ LOI,NBRCT,NDSDT,NDSDE,CTES(100)
      LOGICAL FONPRE,FONDIR
      EXTERNAL FCOMPO,DERID1,PRESS,DIRECT
      EQUIVALENCE  (E2(1),CTES(1)) ,(XD,MDI)
  903 FORMAT(1X,' NITER  =',I5,' NIT=',I5,' MODE=',I4,/,1X,
     +          ' EPSICH =',D12.3,' ICODE=',I5)
  907 FORMAT(5(1X,' E1  (',I2,')=',D15.5))
  908 FORMAT(5(1X,' CTES(',I2,')=',D15.5))
  905 FORMAT(1X,' RO =',D10.3,'  RR =',D10.3,' PENAL =',D10.3)
  102 FORMAT(1X,'I=',I4,' U=',G15.5,' V=',G15.5,' W=',G15.5
     +       ,3I3)
  105 FORMAT(1X,' MAX PRESSURE',2G12.5)
  106 FORMAT(1X,'L = ',I4,' LL = ',I4,' DETER = ',G12.5,' F = ',
     +       3(G12.5,2X)/(T45,3(G12.5,2X)))
10000 FORMAT(1X,18X,' CTR DE CAUCHY',T45,3(G12.5,2X)/(T45,3(G12.5,2X)))
  108 FORMAT(1X,' L=',I4,' PIOLA STRESS',9G12.4)
  302 FORMAT(1X,10X,' =====> ENERGIE',D12.4,4X)
 2102 FORMAT(1X,'I=',I4,' U=',G15.5,' V=',G15.5,2I3)
 2106 FORMAT(1X,'L=',I4,'  LL=',I4,'DETER=',G12.5,' F=',4(G11.4,1X))
C ***************************************************************
C
C           RESOLUTION OF EQUILIBRIUM PROBLEMS IN FINITE
C           INCOMPRESSIBLE ELASTICITY BY AN AUGMENTED
C           LAGRANGIAN METHOD
C
C                 STRAIN ENERGY = FCOMPO(0,F1,F2,F3)
C *******************************************************************
C
C    LECTURES(FORMAT LIBRE) :
C    ------------------------
C       NITER             : NOMBRE D ITERATIONS D UZAWA EXTERNES
C       NIT               : NOMBRE D ITERATIONS DE RELAXATION EXTERNES
C                           SI NUL VARIANTE BERMUDEZ-MORENO
C       MODE              :  3 CORRESPOND A UN PREMIER CALCUL
C                           -1 CORRESPOND A UN CALCUL A PARTIR DE
C                              RESULTATS APPROCHES DEJA CONNUS
C                              ET STOCKES SUR LE SUPPORT NFREPR(1)
C       EPSICH            : PRECISION DEMANDEE POUR L'ALGORITHME
C                           D'UZAWA
C       PENAL             : COEFFICIENT DE PENALISATION (SI CONTACT)
C    LECTURES SI MODE=3
C    ------------------
C       NBRC              : NOMBRE DE CONSTANTES ELASTIQUES PAR SOUS
C                           DOMAINE (E1 EXCLUS)
C       CTES              : CTES(NDSD,NBRC) LES CONSTANTES ELASTIQUES
C
C    ENTREES SCALAIRES
C    -----------------
C       RR                : COEFFICIENT DE REGULARISATION DU LAGRANGIEN
C       E1                : COEFFICIENT D ELASTICITE
C       NDSD              : NOMBRE DE SOUS-DOMAINES
C       NNOD              : NOMBRE DE NOEUDS PAR ELEMENT
C       NPOIN             : NOMBRE DE POINTS PRESSION PAR ELEMENT
C       NGAUSS            : NOMBRE DE POINTS D'INTEGRATION DEPLACEMENTS
C                           PAR ELEMENT
C       NOE               : NOMBRE TOTAL DE NOEUDS
C       NE                : NOMBRE TOTAL D ELEMENTS
C       ICODE             : 1 = PAS DE TERMES SUPPLEMENTAIRES DANS
C                               L'ENERGIE
C                           2 = TERMES SUPPLEMENTAIRES DANS L'ENERGIE
C                               CALCULES PAR DERID1 SUR LES POINTS
C                               PRESSION
C                           3 = TERMES SUPPLEMENTAIRES DANS L'ENERGIE
C                               CALCULES PAR DERID1 SUR LES POINTS
C                               VITESSE
C       IMODE             : 1 = MATRICE DE PRECONDITIONNEMENT PROFIL
C                           2 =  -'-             -'-          MORSE
C                           3 =                               PROFIL M.S
C       NF,NI MATR        :  SUPPORT ET NIVEAU DE MUA M.S
C       NF,NI BA          :  SUPPORT ET NIVEAU DE B M.S
C       NDIME             :  DIMENSION DE L'ESPACE
C       NDIM              :  NOMBRE DE VARIABLES SPATIALES
C       IEAXI             : 0 CAS NON AXISYMETRIQUE
C                           1 AXISYMETRIQUE SANS TORSION
C                           2 AXISYMETRIQUE AVEC TORSION
C
C    ENTREES VECTORIELLES DIMENSIONNEES A NOE*NDIM
C    -----------------------------------------------
C       PU                : SECOND MEMBRE PERMANENT POUR
C                            LES DEPLACEMENTS
C       JLOGU             : INDICATEUR DES NOEUDS A PARAMETRES IMPOSES
C
C    ENTREES VECTORIELLES
C    ---------------------
C       NOSUB(NE)               : NUMERO DE SOUS-DOMAINE
C       DETC(NPOIN,NE)          : VOLUME DU SOUS ELEMENT
C                                 ASSOCIE AU POINT
C       PHI(NPOIN,NNOD,NDIM,NE) : DERIVEE EN X:PHI(.,.,1,.),Y,Z DES
C                                 FONCTIONS DE BASE LOCALE
C       NU(NNOD,NE )            : NUMERO DES NOEUDS ASSOCIES A L ELEMENT
C
C    ENTREES MATRICIELLES
C    ---------------------
C       MAT4CU,MAT5CU,DMATCU: MATRICE DE PRECONDITIONNEMENT
C       MAT4U,MAT5U,DMAT6U  : MATRICES DU PROBLEME
C
C    SORTIES
C    --------
C       U(NOE,NDIM)                  : DEPLACEMENTS
C       F(NPOIN,NDIM*NDIM,NE)        : GRADIENT DES DEPLACEMENTS
C       G(NPOIN,NDIM,NE)             : VALEURS SINGULIERES DE F
C       ART(NPOIN,NDIM*NDIM,NE)      : MULTIPLCATEUR DE GRAD(U)=F
C
C    TABLEAUX DE TRAVAIL
C    -------------------
C       R1AUX(1),R3AUX(1),R2AUX(1),ZAUX(1),GAUX(1)
C
C *******************************************************************
C PROGRAMMEUR :PATRICK LE TALLEC
C -------------------------------------------------------------------
C                *************
C                * READINGS  *
C                *************
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      NFREP1 = NFREPR(1)
      NFREP2 = NFREPR(2)
      NDSDT  = NDSD
      N2     = NDIM*NDIM
      CALL LECTU3(1,NITER,NIT,MODE)
      CALL LIBRDP(EPSICH)
      PENAL = 0.
      IF ( NCLRL .NE. 0 ) CALL LIBRDP(PENAL)
      WRITE (IMPRIM,903) NITER,NIT,MODE,EPSICH
     +      ,ICODE
      IF (MODE .LE. 2) THEN
C
C        READINGS OF STORED RESULTS(NOT FOR THE FIRST RUN)
C        -------------------------------------------------
         REWIND NFREP1
         READ(NFREP1)LOI,NBRCT,(CTES(I),I = 1,NBRCT),RO,PENAL
         READ(NFREP1) ((U(I,J),J=1,NDIM),I = 1,NOE)
         READ(NFREP1) (((F(LL,I,L),   LL = 1,NPOIN),I = 1,N2),L = 1,NE)
         READ(NFREP1) (((G(LL,I,L),   LL = 1,NPOIN),I = 1,NDIM),L = 1,
     +                NE)
         READ(NFREP1) (((ART(LL,I,L), LL = 1,NPOIN),I = 1,N2),L = 1,NE)
      ELSE
C
         CALL LECTU1(1,NBRC1)
         NBRCT = NBRC1*NDSD
         CALL LECTUT(5,CTES,NBRCT*2)
         LOI   = 0
         RO    = RR
         DO 3 I = 1,NOE
         DO 3 J = 1,NDIM
            U(I,J) = 0.
    3    CONTINUE
C        **************************************
C        * INITIALISATION FIRST RUN ONLY     *
C        **************************************
         CALL AZEROD(NPOIN,N2,NE,F)
         CALL AZEROD(NPOIN,N2,NE,ART)
         DO 202 L = 1,NE
             NDSDE = NOSUB(L)
             DO 202 LL = 1,NPOIN
                DO 202 I = 1,NDIM
                   F(LL,(I-1)*NDIM+I,L)   = 1.
                   ART(LL,(I-1)*NDIM+I,L) = E1(NDSDE)
                   G(LL,I,L)              = 1.
  202       CONTINUE
         TOL = 1.
         CALL RESOLU(M,NE,NOE,NDIM,NNOD,NPOIN,NGAUSS,IEAXI,NCLRL,TOL,
     +               PENAL,RR,E1,NDSD,NOSUB,NFAUX,COOR,PU,LATER,IBDC5,
     +               BDC6,JLOGU,NU,DETC,PHI,IPRES,F,ART,ICODE,
     +               MAT4G,MAT5G,DMAT6G,MAT4U,MAT5U,DMAT6U,IMOD,U,R1AUX,
     +               R2AUX,R3AUX,GAUX,ZAUX,POID,FGRAD,ITERGC,ERROR,
     +               DERID1,NDIME,NFMATR,NIMATR,NFBA,NIB,FONPRE,PRESS)
      END IF
         WRITE (IMPRIM,907) (I, E1(I),I=1,NDSD)
         WRITE (IMPRIM,908) (I,CTES(I),I=1,NBRCT)
         WRITE (IMPRIM,905) RO,RR,PENAL
      DO 1 I =1,NDSD
         CTES(NBRCT+I) = E1(I)
    1 CONTINUE
C
C    ===== ANISOTROPIE ?
C
      IAN = 0
      DO 2354 NDSDE = 1,NDSD
         IF (CTES(2*NDSD + NDSDE).LE. .5) IAN = 1
 2354 CONTINUE
C
C    ======= CALCUL DES DIRECTIONS PRIVILEGIEES
C
      IF (IAN .NE. 0) THEN
C        ADRESSER
         CALL READRE(2,':DIR',IADIR,NDIM*NE,M,N)
C        REMPLIR
         IAD = IADIR
         DO 5634 LL = 1,NE
            X(1) = 0.
            X(2) = 0.
            X(3) = 0.
            DO 5635 N  = 1,NNOD
            DO 5635 ID = 1,NDIME
               X (ID) = X(ID) + COOR(ID,NU(N,LL))
 5635       CONTINUE
            X(1) = X(1)/NNOD
            X(2) = X(2)/NNOD
            X(3) = X(3)/NNOD
            DO 5634 J  = 1,NDIM
               NDSDE  = NOSUB(LL)
               IF (FONDIR) THEN
                  XD     = DIREC1(M,J,NDSDE,X(1),X(2),X(3))
               ELSE
                  XD     = DIRECT(J,NDSDE,X(1),X(2),X(3))
               END IF
               M(IAD) = MDI
               IAD    = IAD + 1
5634     CONTINUE
      END IF
C     **************
C     * ITERATIONS *
C     **************
C
C     EXTERNAL LOOP
C     --------------
C
C               CALCUL D'ERREUR INITIALE
C
      IF (NIT .EQ. 0) RO = RR*.6
      ITER=0
      TOL = 0.
      CALL MULTI(ITER,TOL,F,NE,NOE,U,NU,PHI,ART,E1,E2,NDSD,NOSUB,
     +           NNOD,NPOIN,NDIM,IEAXI,ECAM,ECAMAX)
      ECAM = ECAM/100.
      TOL = .0001
      DO 31 ITER = 1,NITER
C
C     INTERNAL LOOP
C     -------------
      DO 32 IT = 1,MAX(NIT,1)
         ECER = TOL*ECAM**2
      CALL DIRICA(NE,NOE,NDIM,IEAXI,U,NU,F,G,ART,RR,
     +            E1,E2,NDSD,NOSUB,PHI,NNOD,NPOIN,FCOMPO,ECER,M(IADIR))
      IF (NIT .EQ. 0)
     +    CALL MULTI(ITER,RO,F,NE,NOE,U,NU,PHI,ART,E1,E2,NDSD,NOSUB,
     +    NNOD,NPOIN,NDIM,IEAXI,ECAM,ECAMAX)
      CALL RESOLU(M,NE,NOE,NDIM,NNOD,NPOIN,NGAUSS,IEAXI,NCLRL,TOL,PENAL,
     +           RR,E1,NDSD,NOSUB,NFAUX,COOR,PU,LATER,IBDC5,BDC6,JLOGU,
     +           NU,DETC,PHI,IPRES,F,ART,ICODE,MAT4G,MAT5G,
     +           DMAT6G,MAT4U,MAT5U,DMAT6U,IMOD,
     +           U,R1AUX,R2AUX,R3AUX,GAUX,ZAUX,POID,FGRAD,ITERGC,
     +           ERROR,DERID1,NDIME,NFMATR,NIMATR,NFBA,NIB,FONPRE,PRESS)
   32 CONTINUE
C
C     ACTUALISATION OF THE MULTIPLIER
C     -------------------------------
      CALL MULTI(ITER,RR,F,NE,NOE,U,NU,PHI,ART,E1,E2,NDSD,NOSUB,
     +           NNOD,NPOIN,NDIM,IEAXI,ECAM,ECAMAX)
      IF(MOD(ITER,5) .EQ. 1 .OR. ITER .EQ. NITER) THEN
C
C        CALCUL DE L ENERGIE
C
         ENERG   = 0.D0
         DO 33 L = 1,NE
         NDSDE   = NOSUB(L)
         DO 33 I = 1,NPOIN
            SURF = DETC(I,L)
            IF (CTES(2*NDSD+NDSDE).GT. .5) THEN
               DO 330 K = 1,NDIM
                  DLAM(K) = 0.
                  FF(K)   = G(I,K,L)
  330          CONTINUE
               CALL FCOMPO(E1(NDSDE),DLAM,FF,EI3,DX,DXX,INC,-1)
            ELSE
               DO 331 K =1,NDIM*NDIM
  331           FF9(K)=F(I,K,L)
               CALL DOGDA9(E1(NDSDE),FF9,FF9,EI3,DX9,DXX9,1,
     +                  0.D0,-1,IEAXI)
            END IF
            ENERG = ENERG + SURF*EI3
   33    CONTINUE
         WRITE (IMPRIM,302) ENERG
      END IF
         IF (ECAM .LT. EPSICH .AND. ECAMAX .LT. 30*EPSICH) GO TO 34
   31 CONTINUE
C
C     **************************
C     * PRINTINGS AND WRITINGS *
C     **************************
C
   34 REWIND NFREP2
      WRITE(NFREP2)LOI,NBRCT,(CTES(I),I = 1,NBRCT),RO,PENAL
      WRITE(NFREP2) ((U(I,J),J=1,NDIM),I = 1,NOE)
      WRITE(NFREP2) (((F(LL,I,L),   LL = 1,NPOIN),I = 1,N2),L = 1,NE)
      WRITE(NFREP2) (((G(LL,I,L),   LL = 1,NPOIN),I = 1,NDIM),L = 1,NE)
      WRITE(NFREP2) (((ART(LL,I,L), LL = 1,NPOIN),I = 1,N2),L = 1,NE)
C
C   CALCUL DES CONTRAINTES DE CAUCHY ET DES EFFORTS NODAUX
C   ------------------------------------------------------
      CALL CONTRC(NE,NOE,NDIM,IEAXI,U,NU,F,G,ART,
     +                  E1,E2,NDSD,NOSUB,PHI,NNOD,NPOIN,
     +                  DETC,FCOMPO)
      NBRE2 = NE
      IF(IMPRE.LE.6) NBRE2 = MIN(10,NE,NOE)
      IF(IMPRE.LE.2) NBRE2 = 0
      NBRE1 = NOE
      IF(NBRE2.LE.10) NBRE1 = NBRE2
      IF(NBRE2 .NE. 0 .AND. NDIM.EQ. 3) THEN
         WRITE (IMPRIM,102) (I,U(I,1),U(I,2),U(I,3),JLOGU(I,1)
     +         ,JLOGU(I,2),JLOGU(I,3),I = 1,NBRE1)
         DO 1000 L = 1,NBRE2
         DO 1000 LL = 1,NPOIN
                CALL GRAD(L,LL,NOE,U,NU,UX,PHI,NNOD,NPOIN,NDIM,IEAXI)
                DELT=(1.+UX(1))*((1.+UX(5))*(1.+UX(9))-UX(6)*UX(8))
     +               -UX(4)*(UX(2)*(1.+UX(9))-UX(3)*UX(8))
     +               +UX(7)*(UX(2)*UX(6)-UX(3)*(1.+UX(5)))
                WRITE (IMPRIM,106) L,LL,DELT,((F(LL,3*(J-1)+I,L),
     +                             J=1,3),I = 1,3)
                WRITE (IMPRIM, 10000) ((ART(LL, 3*(J-1)+I,L),
     +                             J=1,3),I=1,3)
 1000    CONTINUE
      ELSE IF (NDIM .EQ. 2 .AND. NBRE2 .NE. 0) THEN
         WRITE (IMPRIM,2102) (I,U(I,1),U(I,2),JLOGU(I,1),
     +      JLOGU(I,2),I = 1,NBRE1)
         DO 800 L = 1,NBRE2
         DO 800 LL = 1,NPOIN
            CALL GRAD(L,LL,NOE,U,NU,UX,PHI,NNOD,NPOIN,NDIM,0)
            DELT = (1+UX(1))*(1+UX(4))-UX(2)*UX(3)
            WRITE(IMPRIM,2106) L,LL,DELT,(F(LL,I,L),I=1,4)
  800    CONTINUE
      END IF
      END
