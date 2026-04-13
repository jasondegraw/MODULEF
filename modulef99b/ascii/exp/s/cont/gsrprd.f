      SUBROUTINE GSRPRD (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SMCL,SM,RES,NTYP,
     .                     TVCU,IDNF,XMU,G,GI,UNTPRE)
C
C***********************************************************************
C     BUT : RESOLUTION DU SYSTEME LINEAIRE PAR LA METHODE DE
C           GAUSS-SEIDEL SURRELAXEE PROJETEE POUR UN STOCKAGE PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,ETURES
      INTEGER          IDNF(2,*),LIMCOL(NTDL),M(*),MUA4(NTDL+1),
     .                 LIMLIG(NTDL),NTYP(NTDL,2)
      DOUBLE PRECISION C0,EPS,G(*),GI(*),MUA5(*),OMEGA,PRES1(2),
     .                 RES(NTDL),SM(NTDL),SMCL(NTDL),SMDLB,SMDLL,
     .                 SMIDLB,SMIDLL,SUM,SUP,S1,S1D,S1N,TVCU(*),
     .                 UNT(NTDL),UNTPRE(NTDL),XMU(*)
      COMMON /CTFPAR/  NTDL,CTFPA1(7),NBNF,CTFPA2(6)
      COMMON /CTFRES/  CTFRE1,ITERAT,IREACT,ITERAI,MAXITR,MINITR,
     .                 CTFRE2(2),OMEGA,CTFRE3(4),SUM,EPS,CTFRE4(3)
      COMMON /CTFROT/  ITFR,EPSFR,VALEPS(8)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,CTFLO2(9)
      COMMON /CTFINT/  CTFIN1(4),S1,CTFIN2(3),ETURES,CTFIN3
      COMMON /CTFMMG/  CTFMM1(4),SUP,CTFMM2(5)
C
 1000 FORMAT (I19,D20.7)
C
      IMPRE    = IINFO ('BAVARD')
      IW       = IINFO ('I')
      EPSFR    = VALEPS(1)
      IREACT   = 1
      ITFR     = 1
      ITEPRI   = MAX0 (MINITR/10,1)
      PRES1(1) = .0D0
      PRES1(2) = .0D0
C
C - - IMPRESSIONS INITIALES
C
      IF (IMPRE.GE.6)  CALL PRINT0 (G)
C
      ITERAT = 0
      ITERAI = 0
C
C - - POINT DE RETOUR DE L'ITERATION :
C - - ITERAT : NOMBRE D'ITERATIONS DE GAUSS-SEIDEL,
C - - ITERAI : NOMBRE D'ITERATIONS ENTRE DEUX IMPRESSIONS
C
    1 ITERAT = ITERAT+1
      ITERAI = ITERAI+1
C
      IF (ITERAT.GT.MAXITR)  THEN
         CALL RESIDP (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,RES)
         CALL PRINT1 (RES)
         RETURN
      END IF
C
C - - RESOLUTION DU SYSTEME A*UNT = SMCL
C
      CALL TRTATA (UNT,UNTPRE,2*NTDL)
      CALL RESOPD (MUA5,MUA4,LIMLIG,LIMCOL,NTYP,TVCU,G,UNT,SMCL)
C
C - - TEST DE CONVERGENCE SUR LA VARIATION RELATIVE
C
      IF (.NOT.ETURES)  THEN
         S1D = 0.D0
         S1N = 0.D0
         DO 2 I=1,NTDL
         S1N = S1N+DABS (UNT(I)-UNTPRE(I))
    2    S1D = S1D+DABS (UNT(I))
         S1  = S1N/S1D
      ELSE
C
C - - TEST DE CONVERGENCE SUR LES RESIDUS
C
*--------------------------------------------------< CALCUL DE RESIDUS >
*
* - - PASSAGE DE MUA-R AVEC C.-L. A MUA-D SANS C.-L.
*
         CALL CHANRD (M,MUA5)
*
* - - CALCUL DU VECTEUR RESIDU :
* - - POUR LES NOEUDS DE CONTACT, MISE A ZERO :
* - -      DES COMPOSANTES NORMALES,
* - -      DES COMPOSANTES TANGENTIELLES,
* - - POUR LES EQUATIONS BLOQUEES EN C.-L., MISE A ZERO
* - - CALCUL DE LA SOMME SMDLL DES CARRES DES SECONDS MEMBRES HORMIS
* - - LES EQUATIONS BLOQUEES EN C.-L. ET CELLES DONT RES(IEQ) < 0.D0
*
         S1    = 0.D0
         SMDLL = 0.D0
         DO 3 IEQ=1,NTDL
         RES (IEQ) = 0.D0
         SMIDLL    = 0.D0
         ICODE     = NTYP(IEQ,1)
         IF (ICODE.GE.0)  THEN
            IF (ICODE.LT.4)
     .         CALL RESEQP (IEQ,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,RES(IEQ))
            IF (ICODE.EQ.2 .OR. ICODE.EQ.3)  THEN
               IF (RES(IEQ).GE.0.D0)  SMIDLL = SM(IEQ)*SM(IEQ)
               RES (IEQ) = .0D0
            ELSE IF (ICODE.EQ.4)  THEN
               RES(IEQ) = .0D0
               SMIDLL   = SM(IEQ)*SM(IEQ)
            ELSE IF (ICODE.EQ.0)  THEN
               SMIDLL   = SM(IEQ)*SM(IEQ)
            END IF
         END IF
         S1    = S1    + RES(IEQ)*RES(IEQ)
    3    SMDLL = SMDLL + SMIDLL
*
* - - REALISATION DES SOMMES DE (A(I,I)*U(I))**2 POUR U(I) IMPOSE NON
* - - NUL RECUPERE DANS SMDLB
*
         IF (ITERAT.EQ.1)  THEN
            SMDLB = .0D0
            NBDLB = 0
            DO 4 IEQ=1,NTDL
            IF (NTYP(IEQ,1).EQ.-2)  THEN
               SMIDLB = MUA5(MUA4(IEQ+1))*UNT(IEQ)
               SMDLB  = SMDLB + SMIDLB*SMIDLB
               NBDLB  = NBDLB + 1
            END IF
    4       CONTINUE
            SMDLB = DBLE (NBDLB)*SMDLB/DBLE (NTDL)
         END IF
*
* - - CALCUL DE S1 TERMINAL
*
         S1 = DSQRT ( S1/ (SMDLL + SMDLB) )
*
* - - REMPLACEMENT DE LA MATRICE SANS C.-L. (MUA-D) PAR LA MATRICE AVEC
* - - C.-L. (MUA-R)
*
         CALL CHANDR (M,MUA5)
*-------------------------------------------< FIN DE CALCUL DE RESIDUS >
      END IF
C
      IF (IMPRE.LT.10)  THEN
         PRES1(1) = PRES1(2)
         PRES1(2) = S1
      ELSE
         WRITE (IW,1000)  ITERAT,S1
      END IF
C
      IF (S1.GT.EPS)  THEN
         IF (ACTGFR)  THEN
            IF (S1.LE.DBLE (EPSFR) .AND. ITFR.LT.8)  THEN
               IREACT = IREACT+1
               CALL REACTP (MUA4,MUA5,LIMLIG,LIMCOL,UNT,SMCL,IDNF,XMU,
     .                      GI,G)
               ITFR  = ITFR+1
               EPSFR = VALEPS(ITFR)
               IF (IMPRE.GE.6)  CALL PRINT2 (IMPRE,PRES1,IDNF,G,GI,
     .                                       UNTPRE,UNTPRE(NTDL/2+1))
            END IF
         ELSE
            IF (IMPRE.LT.10)  THEN
               IF (ITERAI.EQ.ITEPRI)  THEN
                  ITERAI = 0
                  IF (IMPRE.GE.6)  CALL PRINT2 (IMPRE,PRES1,IDNF,G,GI,
     .                                          UNTPRE,UNTPRE(NTDL/2+1))
               END IF
            END IF
         END IF
         GOTO 1
      ELSE IF (ITERAT.LT.MINITR)  THEN
         IF (IMPRE.LT.10)  THEN
            IF (ITERAI.EQ.ITEPRI)  THEN
               ITERAI = 0
               IF (IMPRE.GE.6)  CALL PRINT2 (IMPRE,PRES1,IDNF,G,GI,
     .                                       UNTPRE,UNTPRE(NTDL/2+1))
            END IF
         END IF
         GOTO 1
      END IF
C
C - - TEST DE CONVERGENCE SUR LE SUP DES SEUILS DE GLISSEMENT
C
      IF (ACTGFR)  THEN
         IREACT = IREACT+1
         CALL REACTP (MUA4,MUA5,LIMLIG,LIMCOL,UNT,SMCL,IDNF,XMU,GI,G)
         CALL SUPSFR (G,GI)
C
         IF (SUP.GT.1.D-3)  THEN
            IF (IMPRE.GE.6)  CALL PRINT3 (IMPRE,PRES1,IDNF,G,GI,
     .                                    UNTPRE,UNTPRE(NTDL/2+1))
            GOTO 1
         ELSE
            IREACT = IREACT - 1
            CALL TRTATA (GI,G,2*NBNF)
            IF (IMPRE.GE.6 .AND. IMPRE.LT.10)
     .                WRITE (IW,1000)  ITERAT-1,PRES1(1),ITERAT,PRES1(2)
         END IF
      END IF
C
C - - IMPRESSION DES SEUILS DE GLISSEMENT ET CALCUL DU RESIDU FINAUX
C
      IF (IMPRE.GE.6)  THEN
         IF (.NOT.ACTGFR .AND. IMPRE.LT.10)  WRITE (IW,1000)
     .                                 ITERAT-1,PRES1(1),ITERAT,PRES1(2)
         CALL PRINT4 (IDNF,G)
      END IF
      CALL RESIDP (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,RES)
C
      END
