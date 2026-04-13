      SUBROUTINE TRCND3(M,  TYN2,TYN4,TYN5,TYN7,
     +     MAI2,MAIC,MAID,MAIE,MAIK,MAIL,  COOR4,  B4,DB4,  COORD,XXX,
     +     NTYP,  NDSM,NDSMT)
C **********************************************************************
C    BUT :    REMPLIR LE TABLEAU DES COORDONNEES PLUS DEFORMEE
C    ----                  CAS ND = 0  A PARTIR D'UN MAILLAGE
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
C            XXX     : RAPPORT D'AMPLIFICATION
C            NTYP    : TYPE DE LA S.D B
C            NDSM    : NOMBRE DE SECOND MEMBRES
C            NDSMT   : SECOND MEMBRES A VISUALISER
C   EN SORTIE :
C   ----------
C             COORD   : TABLEAU  COORD = COOR4 + XXX * B4
C   LIMITE D'UTILISATION:
C  ----------------------    LES SOMMETS SONT DES NOEUDS
C                            TABLEAU TYN7 NON SEGMENTE (TESTE)
C                            S.D. NDL1 INITIALISEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           B. MULLER     INRIA OCTOBRE 87
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C **********************************************************************
      INTEGER M(*),MAI2(*),MAIC(*),MAID(*),MAIE(*),MAIL(*)
      INTEGER TYN2(*),TYN4(*),TYN5(*),TYN7(*)
      REAL COOR4(*),B4(*),MAIK(*),COORD(*)
      DOUBLE PRECISION DB4(*)

      DIMENSION NOPO(20),NONO(20),COOR(60)
      LOGICAL LOGUE
      CHARACTER*4 CHAR4,CMNEMO
      EXTERNAL CHAR4,NDL,MNEMO
      DATA NDIM/3/
C
  200 FORMAT(' **ERREUR TRCND3 : TYPE NON RECONNU :',I6)                #F
  300 FORMAT(' **ERREUR TRCND3 : LES POINTS NE SONT PAS DES NOEUDS')    #F
  550 FORMAT(' **ERREUR TRCND3 : TABLEAU 7 DE LA S.D. TYNO SEGMENTE')   #F
  600 FORMAT(' %%WARNING TRCND3: LE NOEUD ',I6,' A MOINS DE D.L. "VN"', #F
     +       ' QUE NDIM',/,'        ON MET LES DEPLACEMENTS A ZERO')    #F
C
C 200 FORMAT(' **ERROR TRCND3 : TYPE NOT KNOWN :',I6)                   #GB
C 300 FORMAT(' **ERROR TRCND3 : POINTS ARE NOT NODES')                  #GB
C 550 FORMAT(' **ERROR TRCND3 : THE ARRAY 7 OF THE DS TYNO IS ',        #GB
C    +       'SEGMENTED')                                               #GB
C 600 FORMAT(' %%WARNING TRCND3: THE NODE ',I6,' HAS LESS FD  "VN"',    #GB
C    +       ' THAN NDIM',/,'        WE SET THE DISPLACEMENT TO ZERO')  #GB
C
      ENORME = RINFO('GRAND')/2
      IMPRIM = IINFO('I')
      NTYELM = MAI2(3)
      NOE    = TYN2(1)
      NE     = TYN2(7)
      NSEG   = TYN2(5)
      NDLMAX = TYN2(9)
      IF (NSEG.NE.1) THEN
         WRITE(IMPRIM,550)
         STOP
      END IF
      MNEMO0 = MNEMO(1,CMNEMO,0)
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

C---TABLEAU DES NUMEROS DES DL AVEC MNEMO=VN
      IADLVN = 0
      CALL READRE(1,':DLV',IADLVN,NDLMAX,M,NRET)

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
          NTDLVN = 0
          NTOTDL = 0
          IITYN4 = IDTYN4
          DO II=1,TYN2(3)
             NUINCO = TYN4(IITYN4)
             NBDLIN = TYN4(IITYN4+1)
             DO IJ=1,NBDLIN
                NTOTDL = NTOTDL + 1
                IF (TYN4(IITYN4+1+IJ).EQ.MNEMO0) THEN
                   NTDLVN = NTDLVN + 1
                   M(IADLVN+NTDLVN-1) = NTOTDL
                END IF
             END DO
             IITYN4 = IITYN4 + 2 + NBDLIN
             IF (IITYN4.GT.IFTYN4) GOTO 37
          END DO
 37       CONTINUE
C------TEST SUR LE NOMBRE TOTAL DE D.L. AVEC MNEMO=VN
          IF (NTDLVN.LT.NDIM) THEN
             WRITE(IMPRIM,600) I
             DO IIX=1,NDIM
                COORD((I-1)*NDIM+IIX) = COOR4((I-1)*NDIM+IIX)
             END DO
             IF (M(IAD) .LT. -1) LOGUE = .FALSE.
          ELSE
C-------CAS NORMAL: NTDLVN >= NDIM (SI =, ON PREND LES 1ER)
             IIC  = (I-1) * NDIM
             DO IIX=1,NDIM
                IIC  = IIC + 1
                IIDL = M(IADLVN+IIX-1)
                IINDL = NDL(I)
                IIB4  = NDSM*(IINDL+IIDL-1)+NDSMT
                COORD(IIC) = COOR4(IIC) + XXX * B4(IIB4)
             END DO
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
              IIC  = (I-1) * NDIM 
              IIC1 = (NOEU1-1) * NDIM
              IIC2 = (NOEU2-1) * NDIM
              DO IIX=1,NDIM
                 COORD(IIC+IIX)=(COORD(IIC1+IIX)+COORD(IIC2+IIX))/2
              END DO
            ENDIF
   50     CONTINUE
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
          NTDLVN = 0
          NTOTDL = 0
          IITYN4 = IDTYN4
          DO II=1,TYN2(3)
             NUINCO = TYN4(IITYN4)
             NBDLIN = TYN4(IITYN4+1)
             DO IJ=1,NBDLIN
                NTOTDL = NTOTDL + 1
                IF (TYN4(IITYN4+1+IJ).EQ.MNEMO0) THEN
                   NTDLVN = NTDLVN + 1
                   M(IADLVN+NTDLVN-1) = NTOTDL
                END IF
             END DO
             IITYN4 = IITYN4 + 2 + NBDLIN
             IF (IITYN4.GT.IFTYN4) GOTO 47
          END DO
 47       CONTINUE
C------TEST SUR LE NOMBRE TOTAL DE D.L. AVEC MNEMO=VN
          IF (NTDLVN.LT.NDIM) THEN
             WRITE(IMPRIM,600) I
             DO IIX=1,NDIM
                COORD((I-1)*NDIM+IIX) = COOR4((I-1)*NDIM+IIX)
             END DO
             IF (M(IAD) .LT. -1) LOGUE = .FALSE.
          ELSE
C-------CAS NORMAL: NTDLVN >= NDIM (SI =, ON PREND LES 1ER)
             IIC  = (I-1) * NDIM
             DO IIX=1,NDIM
                IIC  = IIC + 1
                IIDL = M(IADLVN+IIX-1)
                IINDL = NDL(I)
                IIB4  = NDSM*(IINDL+IIDL-1)+NDSMT
                COORD(IIC) = COOR4(IIC) + XXX * DB4(IIB4)
             END DO
             IF (M(IAD) .LT. -1) LOGUE = .FALSE.
          END IF

   20   CONTINUE

C---INTERPOLATIONS EVENTUELLES
        IF (.NOT. LOGUE) THEN
          DO 60 I = 1 , NOE
            IAD  = IANTPC + 3*(I-1)
            IF (M(IAD) .LT. -1) THEN
C             ON INTERPOLE
C        NOEUD INTERNE ON PASSE
              NPOS = -M(IAD)
              NOEU1 = NPOS/NOE
              NOEU2 = NPOS - NOEU1*NOE
              IIC  = (I-1) * NDIM 
              IIC1 = (NOEU1-1) * NDIM
              IIC2 = (NOEU2-1) * NDIM
              DO IIX=1,NDIM
                 COORD(IIC+IIX)=(COORD(IIC1+IIX)+COORD(IIC2+IIX))/2
              END DO
            ENDIF
   60     CONTINUE

        ENDIF


      ELSE
 
        WRITE(IMPRIM,200) NTYP
        STOP
 
      ENDIF
      CALL TUER('NTCP',M)
      CALL TUER(':DLV',M)
      END
