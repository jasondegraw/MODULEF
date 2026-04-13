      SUBROUTINE COSMCB (M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,NVEC,
     +   NFBS,NIBS,NTAB,FONINT,VALCLR,VALCLD,U0,U1,DU0,DU1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE COSMCB : CREER UNE SD B A PARTIR DE MAIL ET COOR ET
C  ----------------    D'UNE FONCTION ( MEME BUT QUE COSDB )
C  U(I) ( V(I) ) = FONCTION(X(I),Y(I),Z(I)) AU POINT I DE LA SD COOR
C ..................................................................
C    PARAMETRES  :
C    ----------
C     M,XM,DM    : TABLEAU DE TRAVAIL
C     NVEC       : NOMBRE DE VECTEURS (1 OU 2)
C                  SI NVEC > 0 SIMPLE PRECISION , NVEC < 0 DOUBLE P.
C     U0,U1      : VECTEURS DECRIVANT LES DONNEES INITIALES
C     NF(NI)SD   : S.D. MAIL , COOR , B ( LA SOLUTION CALCULEE )
C     LA SOLUTION EXACTE EST CONNUE ET DONNEE PAR LA FONCTION:
C     VALCL1(J,X,Y,Z)  : J  NUMERO DU D.L.  X,Y,Z  COORDONNEES
C     VALCL1(J,X,Y,Z) : IDEM SI PROBLEME EN DOUBLE PRECISION
C     NF(NI)BS   : ETIQUETTE DE LA S.D B DE SORTIE 
C ..................................................................
C    PROGRAMMEUR : C. LEBELTEL ,  1989
C  ...............................................................
      DIMENSION M(*),XM(*),NZB(16),NZMAIL(67),NZCOOR(16),NZTYNO(25)
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DOUBLE PRECISION DU0,DU1,DM(*),VALCLD
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE(NEB,NZB(1))
      LOGICAL FONINT
      EXTERNAL VALCL1,VALCLR,VALCLD
  300 FORMAT(' %% ERREUR COSMCB : NFBS = 0 ET NVEC > 1 ,IMPOSSIBLE')
  400 FORMAT(' ** WARNING COSMCB : LE CAS NFBS < 0 N''EST PAS TRAITE')
  900 FORMAT(1X,78('&')/' MODULE COSMCB : ',20A4/1X,78('&'))
  901 FORMAT(1X,78('&')/' FIN DU MODULE COSMCB '/1X,78('&'))
C
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
      KTITRE = KINFO('TITRE')
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,900) KTITRE
C
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      CALL COTYNO(M,NFMAIL,NIMAIL,NFTYNO,NITYNO,NTATYN)
      CALL SDREST(M,'TYNO',NFTYNO,NITYNO,NZTYNO,25,NCTYNO,ICTYNO)
      IATYN2 = M( ICTYNO + 8  )
      IATYN4 = M( ICTYNO + 14  )
      IATYN7 = M( ICTYNO + 23  )
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NCMAIL,ICMAIL)
      IAMAI2 =  M( ICMAIL + 8  )
      IAMAI3 =  M( ICMAIL + 11  )
      IAMAI5 =  M( ICMAIL + 17  )
C
C
C    TABLEAU NMEM : BOUCLE SUR LE TYPE DE NOEUD
C                   BOUCLE SUR LES INCONNUES VARIATION.
C                   - LES MNEMONIQUES DES D.L. ASSOCIES.
C                   FIN DES 2 BOUCLES.
C    TABLEAU INDI : INDI(K) = SOMME (POUR J = 1,K-1) DES
C                   D.L. ASSOCIES AU J-EM TYPE DE NOEUD.
C    ----------------------------------------------------
C
      NTYNOE = M(IATYN2 + 1)
      NDLMAX = M(IATYN2 + 8)
      IAMNEM = 0
      LMNEM  = NTYNOE * NDLMAX
      CALL READRE(4,'MNEM',IAMNEM,LMNEM,M,NSORTI)
      IAINDI = 0
      LINDI  = NTYNOE + 1
      CALL READRE(1,'INDI',IAINDI,LINDI,M,NSORTI)
C  ---   INITIALISATIONS
      N      = 0
      NDLSOM = 0
      DO 1 I = 1 , LINDI
        M(IAINDI + I - 1) = 0
    1 CONTINUE
C  ---   REMPLIR LES TABLEAUX INDI ET MNEM
      DO 4 NTY = 1,NTYNOE
        NBINCV = M(IAMAI5+NTY-1)
        DO 3 J   = 1,NBINCV
          N = N + 1
          NDLJ = M(IATYN4+N)
          M(IAINDI + NTY) =  M(IAINDI + NTY) + NDLJ
          DO 2 K = 1 , NDLJ
            N = N + 1
            M(IAMNEM + NDLSOM + K - 1) = M(IATYN4 + N)
    2     CONTINUE
          N = N + 1
          NDLSOM = NDLSOM + NDLJ
    3   CONTINUE
          M(IAINDI + NTY) =  M(IAINDI + NTY) +  M(IAINDI + NTY - 1 )
    4 CONTINUE
C  --       --------------------------------       --
C  --       CALCUL A CHAQUE DEGRE DE LIBERTE       --
C  --       --------------------------------       --
C
      IF (NVEC.GT.0) THEN
         NTYB=2
      ELSE IF (NVEC.LT.0) THEN
         NVEC=-NVEC
         NTYB=5
      END IF
      CALL SDREST(M,'COOR',NFCOOR,NICOOR,NZCOOR,16,NCCOOR,ICCOOR) 
      IACOO4 =  M( ICCOOR + 14  )

      IF (NFCOOR .GT. 0) THEN
        READ (NFCOOR) LE,(M(IACOO4+J-1),J=1,LE)
      END IF
      NDIM = M(IAMAI2)
      NOE  = M(IAMAI3+1)
      CALL TYPMOT(NTYB,NBREMO)
      LONGMA = NBREMO * NOE * NDLMAX
      LONGER = 0
C
      IF ( NTYB .EQ. 2 ) THEN
C
C  --    SIMPLE PRECISION  --
C
         CALL READRE(NTYB,'U0  ',IAU0,LONGMA,M,NSORTI)
         IF (NVEC.EQ.2) THEN
            CALL READRE(NTYB,'U1  ',IAU1,LONGMA,M,NSORTI)
         END IF
         IND = 0
         MAX0 =M(IAINDI+M(IATYN7))
         ND =MAX0
         DO 12 I=1,NOE
            NUTYNO = M(IATYN7 + I - 1)
            MINI   = M(IAINDI + NUTYNO - 1) + 1
            MAXI   = M(IAINDI + NUTYNO)
            IF (MAXI .NE. MAX0) ND=0
            DO 11 J = MINI , MAXI
               IND     = IND + 1
               IA4DIM  = IACOO4 + NDIM*(I-1)
               IF (FONINT) THEN
                  U0   = VALCL1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
               ELSE
                  U0   = VALCLR(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
               END IF
               XM(IAU0+IND-1)=U0
               IF ( NVEC .EQ. 2 ) THEN
                  K=NDLSOM+J
                  IF (FONINT) THEN
                     U1 = VALCL1(M,K,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
                  ELSE
                     U1 = VALCLR(K,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
                  END IF
                  XM(IAU1+IND-1)=U1
               END IF
               LONGER=LONGER+1
   11       CONTINUE
   12   CONTINUE
      ELSE IF ( NTYB .EQ. 5 ) THEN
C
C  --  DOUBLE PRECISION  --
C
        CALL READRE(NTYB,'DU0 ',IADU0,LONGMA,M,NSORTI)
        IF (NVEC .EQ. 2) THEN
           CALL READRE(NTYB,'DU1 ',IADU1,LONGMA,M,NSORTI)
        ENDIF
        IND = 0
        MAX0 = M(IAINDI+M(IATYN7))
        ND = MAX0
        DO 20 I=1,NOE
           NUTYNO = M(IATYN7 + I - 1)
           MINI   = M(IAINDI + NUTYNO -1) + 1
           MAXI   = M(IAINDI + NUTYNO)
           IF (MAXI .NE. MAX0) ND=0
           DO 19 J = MINI , MAXI
              IND     = IND + 1
              IA4DIM  = IACOO4 + NDIM*(I-1)
              IF (FONINT) THEN
                 DU0  = VALCL1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
              ELSE
                 DU0  = VALCLD(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
              END IF
              DM((IADU0+1)/2+IND-1)=DU0
              IF (NVEC.EQ.2) THEN
                 K=NDLSOM+J
                 IF (FONINT) THEN
                    DU1  = VALCL1(M,K,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
                 ELSE
                    DU1  =VALCLD(K,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
                 ENDIF
                 DM((IADU1+1)/2+IND-1)=DU1
              END IF
              LONGER=LONGER+1
   19      CONTINUE
   20    CONTINUE
      ELSE
C        CAS NON TRAITE
      END IF
C  --       --------------------------------       --
C  --        DEFINITION DE LA SD.B                 --
C  --       --------------------------------       --
C
C------  TABLEAUX B0 ET B1  ------
C
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      NOMSD = ICHAR4('B   ')
      LB0 = 32
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      CALL INTAB0(CHAR4(NOMSD),NIBS,NTAB,M(IAB0))
C
C------  TABLEAUX B2,B3,B4  ------
C
      LB2 = 11
      LB3 = 2
      LB4 =LONGER*NBREMO
      CALL READRE(1,CHAR4(NB2),IAB2,LB2,M,I)
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
C
      M(IAB2)   = NTYB
      M(IAB2+1) = 2
      M(IAB2+2) = 1
      M(IAB2+3) = LONGER
      M(IAB2+4) = 1
      M(IAB2+5) = 1
      M(IAB2+6) = NOE
      M(IAB2+7) = NVEC
      M(IAB2+8) = ND
      M(IAB2+9) = LONGER
      M(IAB2+10)= -1
C
      M(IAB3)   = 0
      M(IAB3+1) = NOE
C
      NOPFI     = 0
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,NOPFI)
      IF (NFBS .GT. 0 ) THEN
        IF (NTYB .EQ. 2) THEN
         WRITE (NFBS) LB4,(XM(IAU0+IND-1),IND=1,LB4)
          IF (NVEC .EQ. 2) WRITE (NFBS) LB4,(XM(IAU1+IND-1),IND=1,LB4)
        ELSE IF (NTYB .EQ. 5) THEN
         WRITE (NFBS) LB4,(DM((IADU0+1)/2+IND-1),IND=1,LONGER)
          IF (NVEC .EQ. 2) WRITE (NFBS) LB4,(DM((IADU1+1)/2+IND-1),
     +                                       IND=1,LONGER)
        END IF
      ELSE IF (NFBS .EQ. 0) THEN
        IF (NVEC .EQ. 1) THEN
         IF (NTYB .EQ. 2) THEN
           CALL TRTATA(XM,M(IAB4),LB4)
         ELSE IF (NTYB .EQ. 5) THEN
           CALL TRTATA(DM,M(IAB4),LB4)
         END IF
        ELSE
          WRITE (IMPRIM,300)
          STOP
        END IF
      ELSE
        WRITE (IMPRIM,400)
        STOP
      END IF
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,901) 
      END
