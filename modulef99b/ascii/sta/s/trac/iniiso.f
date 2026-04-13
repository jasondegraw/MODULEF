      SUBROUTINE INIISO(COL,SPECTR,COLIMP,VALIMP,VALEUR,ITEST)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INITIALISER DES COULEURS POUR LES ISOVALEURS
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE : SPECTR : CHOIX DU SPECTRE   ( VOIR INIBAS )
C                   = 0  SI SPECTRE MANUEL IMPOSE
C       SI LE SPECTRE A ETE RENTRE A LA MAIN ALORS
C           VALIMP : VALEUR IMPOSEES POUR LES COULEURS DE BASE
C           COLIMP : COULEURS ASSOCIEES A CES VALEURS
C           COLIMP(0) : NOMBRE DE COULEURS DE BASE SI RENTREES A LA MAIN
C           VALEUR : VALEURS DES ISOVALEURS
C  SORTIE : COL : TABLEAU DE COULEURS INITIALISES
C           ITEST = 0 SI TOUT S'EST BIEN PASSE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  E.SALTEL ,(A.GOLGOLAB) INRIA 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NV,SPECTR,IMPRIM
      INTEGER COL(*),COLIMP(0:10)
C     CALCUL COL EN FONCTION DU NOMBRE D'ISO DEMANDE (NV)
      INTEGER MAXCOL,MAXBAS,IINFO
      PARAMETER(MAXCOL=6666)
      INTEGER NBCOLO,I,J,K,KMIN,KMAX,IDEB,ITEST,NDIV,IRES,NSOM,NDIFF
      INTEGER JJ
      REAL RR,GG,BB,DIFFS,DIFFP,VAL
      REAL R(0:MAXCOL),G(0:MAXCOL),B(0:MAXCOL)
      REAL COLBAS(3,10),DRVB(3,10),VALIMP(10),VALEUR(*)
      INTEGER N(9)
C        MXCOU INTERVIENT DANS: INICOL INIISO COULRF
      INTEGER MXCOU
      PARAMETER(MXCOU=20)
      COMMON /COMCHA/ BIDON1(3),NV,BIDON2(4),VALMIN,VALMAX,BIDON3(5)
      REAL BIDON1,BIDON2,BIDON3,VALMIN,VALMAX
      EXTERNAL ZFNDTC,ZLINTM
      INTEGER  ZFNDTC 
      LOGICAL  ZLINTM
C
  100 FORMAT ( ' %% ERREUR INIISO : CERTAINES VALEURS RENTREES A LA ',
     +'MAIN SE TROUVENT'/'  A L''EXTERIEUR DE L''INTERVALLE DES ',
     + ' ISOVALEURS ET NE PEUVENT ETRE INTERPOLEES.')
      IMPRIM = IINFO('IMPRIMANTE')
C
      ITEST = 0
C     --- ORDONNER LES VALEURS SI ELLES SONT RENTREES A LA MAIN
      IF ( SPECTR .EQ. 0 ) THEN
         MAXBAS = COLIMP(0)
         DO 50 I = 1 , MAXBAS-1
            VAL = VALIMP(I)
            DO 51 J = I+1 , MAXBAS
               IF ( VAL .GT. VALIMP(J) ) THEN
                  CALL SWAPR ( VALIMP(I) , VALIMP(J) )
                  CALL SWAPI ( COLIMP(I) , COLIMP(J) )
                  VAL = VALIMP(I)
               ENDIF
   51       CONTINUE
   50    CONTINUE
C       ---- ON AJUSTE LES BORNES
        VALIMP(1) = VALMIN
        VALIMP(MAXBAS) = VALMAX
      ENDIF
C     ---- INITIALISATION DES COULEURS DE BASE
      CALL INIBAS (SPECTR,COLIMP,COLBAS,MAXBAS)
C
      CALL INBCOL(NBCOLO)
      NBCOLO=MIN(NBCOLO,MAXCOL)
      CALL INQTBC(R,G,B,0,NBCOLO-1)
      CALL SETTBC(R,G,B,0,NBCOLO-1,IRES)
        IF ( SPECTR .NE. 0 ) THEN
           NDIV = MAX( NV/(MAXBAS-1) , 1 )
           NDIFF = NV - NDIV*(MAXBAS-1)
           DO 1 I=1,MAXBAS-1
              N(I)=NDIV
    1      CONTINUE
           DO 5 I=1,NDIFF
             N(I) = N(I)+1
    5      CONTINUE
           N(1) = MAX( N(1)-1 , 1 )
           NSOM = 0
           DO 56 I = 1,MAXBAS-1
              NSOM = NSOM+N(I)
   56      CONTINUE
           NDIFF = NV - NSOM - 1
           N(MAXBAS-1) = MAX(N(MAXBAS-1)+NDIFF,1)
        ELSE
C          --- DECOUPAGE DES INTERVALLES
           K = 1
   52      CONTINUE
           DO 53 J= 2 , MAXBAS
              VAL = VALIMP(J)
              IF ( VAL.GT.VALMAX .OR. VAL.LT.VALMIN ) THEN
                 ITEST  =  1
                 WRITE( IMPRIM ,100 )
                 RETURN
              ENDIF
              DO 54 I = K , NV-1
                 IF ( VAL.GE.VALEUR(I) .AND. VAL.LE.VALEUR(I+1) ) THEN
C                   --- VAL EST ENCADREE ENTRE 2 ISOVALEURS
                    DIFFP = VAL - VALEUR(I)
                    DIFFS = VALEUR(I+1) - VAL
                    K = I
                    IF ( DIFFP .LT. DIFFS ) THEN
                       N(J-1) = MAX( 1 , I - K )
                       GOTO 53
                    ELSE
                       N(J-1) = MAX( 1 , I - K + 1 )
                       GOTO 53
                    ENDIF
                 ENDIF
   54         CONTINUE
   53      CONTINUE
           NSOM = 0
           DO 55 I = 1,MAXBAS-1
              NSOM = NSOM+N(I)
   55      CONTINUE
           NDIFF = NV - NSOM - 1
           N(MAXBAS-1) = MAX(N(MAXBAS-1)+NDIFF ,1)
        ENDIF
C        ---
         IF ( MAXBAS .EQ. 2 ) N(1) = NV
C       --- INTERPOLATION
        DO 2 I=1,MAXBAS-1
          DO 3 K=1,3
            DRVB(K,I)=(COLBAS(K,I+1)-COLBAS(K,I)) / FLOAT(N(I))
    3     CONTINUE
    2   CONTINUE
        IF(IRES.NE.0)THEN
C         TABLE DE COULEUR NON MODIFIABLE
C         ===============================
C         ANALYSE DE LA TABLE DE COULEUR POUR DETECTER SI ON A AFFAIRE
C         A UN TERMINAL LINEAIRE EN COULEURS  (NIVEAUX DE GRIS)
          IF(ZLINTM(R,G,B,NBCOLO))THEN
            PRINT*,'INIISO: TERMINAL EN GRISE NON MODIFIABLE NBCOLO='
     +            ,NBCOLO
C           ON COMMENCE PAR LE SOMBRE
            IF(R(1)+G(1)+B(1).LT.R(NBCOLO-1)+G(NBCOLO-1)+B(NBCOLO-1))
     +      THEN
              DO 666 J=1,NV
                I=FLOAT(J*(NBCOLO-1))/NV+0.5
                COL(J)=MIN(MAX(I,1),NBCOLO-1)
  666         CONTINUE
            ELSE
              DO 888 J=1,NV
                I=FLOAT(J*(NBCOLO-1))/NV+0.5
                COL(NV-J+1)=MIN(MAX(I,1),NBCOLO-1)
  888        CONTINUE
            ENDIF
            IF ( SPECTR .LT. 0 ) THEN
               DO 123 JJ = 1 , NV/2
                 CALL SWAPI(COL(JJ),COL(NV-JJ+1))
  123          CONTINUE
            ENDIF
          ELSE
            PRINT*,'INIISO: TERMINAL COULEUR NON_MODIFIABLE NBCOLO='
     +            ,NBCOLO
            I=0
            KMIN=0
            DO 10 J=1,MAXBAS -1
              KMAX=N(J)-1
              IF(J.EQ. MAXBAS-1 )THEN
                KMAX=N(J)
              ENDIF
              DO 11 K=KMIN,KMAX
C               VA DE C1 A C2-EPS  EN RGB
                I=I+1
                RR=COLBAS(1,J)+DRVB(1,J)*K
                GG=COLBAS(2,J)+DRVB(2,J)*K
                BB=COLBAS(3,J)+DRVB(3,J)*K
C               RECHERCHE DE LA COULEUR LA PLUS PROCHE
                COL(I)=ZFNDTC(RR,GG,BB,R,G,B,NBCOLO)
   11         CONTINUE
   10       CONTINUE
            IF(I.LT.NV)THEN
              PRINT*,'INIISO: BIZARD ON N''A PAS TOUT INITIALISE:'
     +          ,' I=',I,' NV=',NV
              K=0
              DO 13 J=I+1,NV
                K=K+1
                COL(J)=COL(K)
   13         CONTINUE
            ENDIF
          ENDIF
        ELSE
C         TABLE DE COULEUR MODIFIABLE
C         ===========================
C         DECALAGE DUE A INICOL (ON UTILISE LES MXCOU-1 PREMIERE COULEUR
C                                 POUR LES REFERENCES)
          IF(NBCOLO.LE.MXCOU)THEN
C           INICOL A DEJA TOUT OCCUPE, ON UTILISE LES MEMES COULEURS
             DO 543 J=1,NV
               I=FLOAT(J*(NBCOLO-1))/NV +0.5
               COL(J)=MIN(MAX(I,1),NBCOLO-1)
  543        CONTINUE
             RETURN
          ENDIF
          I=0
          IDEB=MXCOU-1
          KMIN=0
          DO 20 J=1,MAXBAS-1
            KMAX=N(J)-1
            IF(J.EQ.MAXBAS-1)THEN
              KMAX=N(J)
            ENDIF
            DO 21 K=KMIN,KMAX
C             VA DE C1 A C2-EPS  EN RGB
              I=I+1
              IDEB = IDEB + 1
              PRINT*,'INIISO: ACAUSE OPTIMISEUR...  I=',I
              R(IDEB)=COLBAS(1,J)+DRVB(1,J)*K
              G(IDEB)=COLBAS(2,J)+DRVB(2,J)*K
              B(IDEB)=COLBAS(3,J)+DRVB(3,J)*K
              COL(I)=IDEB
   21       CONTINUE
   20     CONTINUE
          IF(I.LT.NV)THEN
            PRINT*,'INIISO: BIZARD ON N''A PAS TOUT INITIALISE:'
     +          ,' I=',I,' NV=',NV
            K=0
            DO 22 J=I+1,NV
              K=K+1
              COL(J)=COL(K)
   22       CONTINUE
          ENDIF
          CALL SETTBC(R,G,B,0,IDEB,IRES)
        ENDIF
      END
