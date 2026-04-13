      SUBROUTINE TRNDT3(M,  TYN2,TYN4,TYN5,TYN7,
     +     MAI2,MAIC,MAID,MAIE,MAIK,MAIL,  COOR4,  B4,DB4,  SOLU,
     +     NTYP,  NDT,   NDSM,NDSMT,  VMIN,VMAX)
C **********************************************************************
C    BUT :    RECUPERER LA VALEUR DU NDT DEGRES DE LIBERTE DE B4 (DB4 )
C    ----                  DANS SOLU CAS ND = 0  A PARTIR D'UN MAILLAGE
C                          CONSTRUIT A PARTIR DES NOEUDS
C             CAS 3D
C
C **********************************************************************
C    EN ENTREE :
C    ----------
C            TYN(2 4 5 7 )    : TABLEAUX DE LA S.D. TYNO  (CF GUIDE 2)
C            MAI(2 C D E K L) : TABLEAUX DE LA S.D. MAIL  (CF GUIDE 2)
C            COOR4   : 4 EME TABLEAU DE LA S.D COOR
C            B4 ,DB4 : TABLEAU B4 DE LA S.D B EN SIMPLE OU DOUBLE
C                          PRECISION
C            NTYP    : TYPE DE LA S.D B
C            NDT     : NUMERO DU D.L A VISUALISER , CE NUMERO EST CODE
C                      NDT = 100 * NUMERO DE L'INCONNUE + NUMERO DU CODE
C            NDSM    : NOMBRE DE SECOND MEMBRES
C            NDSMT   : SECOND MEMBRES A VISUALISER
C   EN SORTIE :
C   ----------
C             SOLU    : TABLEAU DES SOLUTIONS UNE VALEUR PAR NOEUDS
C             VMIN    : MINIMUN DE LA SOLUTION
C             VMAX    : MAXIMUN DE LA SOLUTION
C   LIMITE D'UTILISATION:
C  ----------------------    LES SOMMETS SONT DES NOEUDS
C                            TABLEAU TYN7 NON SEGMENTE (TESTE)
C                            S.D. NDL1 INITIALISEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          B. MULLER     INRIA OCTOBRE 87
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C **********************************************************************
      INTEGER M(*),MAI2(*),MAIC(*),MAID(*),MAIE(*),MAIL(*)
      INTEGER TYN2(*),TYN4(*),TYN5(*),TYN7(*)
      REAL COOR4(*),B4(*),MAIK(*),SOLU(*)
      DOUBLE PRECISION DB4(*)

      DIMENSION NOPO(20),NONO(20),COOR(60)
      LOGICAL LOGUE
      CHARACTER*4 CHAR4,CMNEMO0
      EXTERNAL CHAR4,NDL,MNEMO
      DATA NDIM/3/
C
  200 FORMAT(' **ERREUR TRNDT3 : TYPE NON RECONNU :',I6)                #F
  300 FORMAT(' **ERREUR TRNDT3 : LES POINTS NE SONT PAS DES NOEUDS')    #F
  550 FORMAT(' **ERREUR TRNDT3 : TABLEAU 7 DE LA S.D. TYNO SEGMENTE')   #F
C
C 200 FORMAT(' **ERROR TRNDT3 : TYPE NON KNOWN :',I6)                   #GB
C 300 FORMAT(' **ERROR TRNDT3 : POINTS ARE NOT NODES')                  #GB
C 550 FORMAT(' **ERROR TRNDT3 : THE ARRAY 7 OF THE DS TYNO IS ',        #GB
C    +       'SEGMENTED')                                               #GB
C
      ENORME = RINFO('GRAND')/2
      VMAX   = -RINFO('GRAND')
      VMIN   = RINFO('GRAND')
      NUMINC = NDT /100
      NUMMNE = NDT - 100 * NUMINC
      MNEMO0 = MNEMO(NUMMNE,CMNEMO0,0)
      IMPRIM = IINFO('I')
      NTYELM = MAI2(3)
      NOE    = TYN2(1)
      NE     = TYN2(7)
      NSEG   = TYN2(5)
      IF (NSEG.NE.1) THEN
         WRITE(IMPRIM,550)
         STOP
      END IF
      N1 = 1
      LMAX = 0

C---VERIFICATION SOMMAIRE : SI LES NOEUDS SONT DES SOMMETS
      DO 21 I = 1 , NTYELM
        XP1   = MAIK(N1)
        N1    = N1 + 1
        XP2   = MAIK(N1)
        N1    =  N1 + NDIM * MAID(I) - 1
        LMAX  = LMAX + MAID(I)
        XN1   = MAIK(N1)
        N1    = N1 + 1
        XN2   = MAIK(N1)
        IF (XP1 .NE. XN1 .AND. XP2 .NE. XN2) THEN
           WRITE(IMPRIM,300) I
           STOP
        ENDIF
        N1  =N1 + NDIM*MAIE(I) - 1
   21 CONTINUE

C     BOUCLE SUR LES ELEMENTS
      CALL READRE(1,'NPTC',IANTPC,3*NOE,M,NRET)
      IFLAG = 1
      IA5 = 1
      DO 9 I=1,NE
         CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA5,NTYE,NDSDE,
     +               NNO,NONO,NPO,NOPO,COOR,NONO,NCGE,IFLAG)
           DO 8 K=1,NPO
             IAD = IANTPC + 3*(NONO(K)-1)
             M(IAD) = NONO(K)
             M(IAD + 1) = NTYE
             M(IAD + 2) = K
    8      CONTINUE
           NBNOE = (NNO-NPO)/NBAREG(NCGE)
           NOEFR = NBNOE*NBAREG(NCGE) +NPO
C
C       SI NBNOE >1 LE RESULTAT SERA FAUX CAR ON DONNERA LA MEME VALEUR
C       A CHACUN DES NOEUDS
           NPO1 = NPO + 1
           DO 7 K=NPO1,NOEFR
             IAD = IANTPC + 3*(NONO(K)-1)
             NOEU1 = (K-NPO1)/NBNOE + 1
             NOEU2 = NOEU1+1
             IF (NOEU2 .GT. NPO) NOEU2 =1
             M(IAD) =-( NOE*NONO(NOEU1) + NONO(NOEU2) )
             M(IAD + 1) = NTYE
             M(IAD + 2) = K
    7      CONTINUE
           DO 71 K = NOEFR+1,NNO
             M(IAD) = -1
             M(IAD + 1) = NTYE
             M(IAD + 2) = K
   71      CONTINUE
    9    CONTINUE


      IA = 0
      IF (NTYP .EQ. 2) THEN

C---CAS DE S.D.B RELLE SIMPLE PRECISION
        LOGUE = .TRUE.
        DO 10 I  = 1 , NOE
          IAD = IANTPC + 3 * (I-1)
          IF (M(IAD).EQ.-1) GOTO 10
C-----EXTRACTION DES DONNEES CARACTERISTIQUE DU TYPE DE NOEUD
          ITYNOE = TYN7( I )
          IDTYN4 = TYN5( ITYNOE ) + 1
          IF (ITYNOE.NE.TYN2(2)) THEN
             IFTYN4 = TYN5( ITYNOE + 1 )
          ELSE
             IFTYN4 = TYN2( 4 )
          END IF
          NDLAV  = 0
          I0TYN4 = 0
          IITYN4 = IDTYN4
          DO 11 II=1,TYN2(3)
             NUINCO = TYN4(IITYN4)
             NBDLIN = TYN4(IITYN4+1)
             IF (NUINCO.EQ.NUMINC) THEN
                I0TYN4 = IITYN4
                GOTO 37
             ELSE
                IITYN4 = IITYN4 + 2 + NBDLIN
                NDLAV  = NDLAV + NBDLIN
                IF (IITYN4.GT.IFTYN4) GOTO 37
             ENDIF
 11       CONTINUE
 37       CONTINUE
          IF (I0TYN4.NE.0) THEN
C-------L'INCONNUE EST PRESENTE SUR LE NOEUD
             IDLIN = 0
             DO 12 IDLII=1,NBDLIN
                IF (TYN4(I0TYN4+1+IDLII).EQ.MNEMO0) THEN
                   IDLIN = NDLAV + IDLII
                   GOTO 38
                END IF
 12          CONTINUE
 38          IF (IDLIN.EQ.0) THEN
                SOLU(I) = ENORME
                IF (M(IAD) .LT. -1) LOGUE = .FALSE.
             ELSE
                IINDL = NDL(I)
                IIB4  = NDSM*(IINDL+IDLIN-1) + NDSMT
                SOLU(I) = B4( IIB4 )
                VMIN = MIN( VMIN,SOLU(I) )
                VMAX = MAX( VMAX,SOLU(I) )
             END IF
          ELSE
C-------L'INCONNUE N'EST PAS PRESENTE SUR LE NOEUD
             SOLU(I) = ENORME
             IF (M(IAD) .LT. -1) LOGUE = .FALSE.
          END IF

   10   CONTINUE

C---INTERPOLATIONS EVENTUELLES
        IF (.NOT. LOGUE) THEN
          DO 50 I = 1 , NOE
            IAD  = IANTPC + 3*(I-1)
            IF (M(IAD) .LT. -1) THEN
C             ON INTERPOLE
C        NOEUD INTERNE ON PASSE
              NPOS = -M(IAD)
              NOEU1 = NPOS/NOE
              NOEU2 = NPOS - NOEU1*NOE
              SOLU(I) = (SOLU(NOEU1)+SOLU(NOEU2))/2
             ENDIF
   50      CONTINUE
         ENDIF


      ELSE IF(NTYP .EQ. 5) THEN

C---CAS DE S.D.B RELLE DOUBLE PRECISION
        LOGUE = .TRUE.
        DO 20 I  = 1 , NOE
          IAD = IANTPC + 3 * (I-1)
          IF (M(IAD).EQ.-1) GOTO 20
C-----EXTRACTION DES DONNEES CARACTERISTIQUE DU TYPE DE NOEUD
          ITYNOE = TYN7( I )
          IDTYN4 = TYN5( ITYNOE ) + 1
          IF (ITYNOE.NE.TYN2(2)) THEN
             IFTYN4 = TYN5( ITYNOE + 1 )
          ELSE
             IFTYN4 = TYN2( 4 )
          END IF
          NDLAV  = 0
          I0TYN4 = 0
          IITYN4 = IDTYN4
          DO 13 II=1,TYN2(3)
             NUINCO = TYN4(IITYN4)
             NBDLIN = TYN4(IITYN4+1)
             IF (NUINCO.EQ.NUMINC) THEN
                I0TYN4 = IITYN4
                GOTO 47
             ELSE
                IITYN4 = IITYN4 + 2 + NBDLIN
                NDLAV  = NDLAV + NBDLIN
                IF (IITYN4.GT.IFTYN4) GOTO 47
             ENDIF
 13       CONTINUE
 47       CONTINUE
          IF (I0TYN4.NE.0) THEN
C-------L'INCONNUE EST PRESENTE SUR LE NOEUD
             IDLIN = 0
             DO 14 IDLII=1,NBDLIN
                IF (TYN4(I0TYN4+1+IDLII).EQ.MNEMO0) THEN
                   IDLIN = NDLAV + IDLII
                   GOTO 48
                END IF
 14          CONTINUE
 48          IF (IDLIN.EQ.0) THEN
                SOLU(I) = ENORME
                IF (M(IAD) .LT. -1) LOGUE = .FALSE.
             ELSE
                IINDL = NDL(I)
                IIB4  = NDSM*(IINDL+IDLIN-1)*NDSM + NDSMT
                SOLU(I) = DB4( IIB4 )
                VMIN = MIN( VMIN,SOLU(I) )
                VMAX = MAX( VMAX,SOLU(I) )
             END IF
          ELSE
C-------L'INCONNUE N'EST PAS PRESENTE SUR LE NOEUD
             SOLU(I) = ENORME
             IF (M(IAD) .LT. -1) LOGUE = .FALSE.
          END IF

   20   CONTINUE


C---INTERPOLATIONS EVENTUELLES
        IF (.NOT. LOGUE) THEN
C         ON DOIT INTERPOLER
          DO 51 I = 1 , NOE
            IAD  = IANTPC + 3*(I -1)
            IF (M(IAD) .LT. -1) THEN
C             ON INTERPOLE
C        NOEUD INTERNE ON PASSE
              NPOS = -M(IAD)
              NOEU1 = NPOS/NOE
              NOEU2 = NPOS - NOEU1*NOE
              SOLU(I) = (SOLU(NOEU1)+SOLU(NOEU2))/2
             ENDIF
   51      CONTINUE
        ENDIF

      ELSE
 
        WRITE(IMPRIM,200) NTYP
        STOP
 
      ENDIF
      CALL TUER('NTCP',M)
      END
