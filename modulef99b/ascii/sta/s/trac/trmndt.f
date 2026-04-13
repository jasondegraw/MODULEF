      SUBROUTINE TRMNDT(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAI8,MAIC,MAID,MAIE,
     +     MAIG,MAIJ,MAIK,MAIL,COOR4,B4,DB4,SOLU,NTYP,NDT,NDSM,NDSMT,
     +     VMIN,VMAX)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :    RECUPERER LA VALEUR DU NDT DEGRES DE LIBERTE DE B4 (DB4 )
C  ----               DANS SOLU Y COMPRIS SI ND = 0
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  EN ENTREE :
C  ----------
C            MAI(2 3 5 6 7 8 C D E G J K L) : TABLEAU DE LA S.D MAIL
C                                       VOIR DOC NUMERO 2
C            COOR4   : 4 EME TABLEAU DE LA S.D COOR
C            B4 ,DB4 : TABLEAU B4 DE LA S.D B EN SIMPLE OU DOUBLE
C                          PRECISION
C            NTYP    : TYPE DE LA S.D B
C            NDT     : NUMERO DU D.L A VISUALISER , CE NUMERO EST CODE
C                      NDT = 100 * NUMERO DE L'INCONNUE + NUMERO DU CODE
C                            DU MNEMONIQUE
C            NDSM    : NOMBRE DE SECOND MEMBRES
C            NDSMT   : SECOND MEMBRES A VISUALISER
C  EN SORTIE :
C  ----------
C             SOLU    : TABLEAU DES SOLUTIONS UNE VALEUR PAR NOEUDS
C             VMIN    : MINIMUN DE LA SOLUTION
C             VMAX    : MAXIMUN DE LA SOLUTION
C  LIMITE D'UTILISATION:
C  ----------------------  LES SOMMETS SONT DES NOEUDS
C                      LES INCONNUES DOIVENT ETRE LES MEMES DANS TOUS
C                      LES TYPES DE NOEUDS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER     INRIA FEVRIER 87
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ......................................................................
      DIMENSION NOPO(20),NONO(20),COOR(60)
      DIMENSION M(*),MAI2(*),MAI3(*),MAI5(*),MAI6(*),MAI7(*),MAI8(*),
     +      MAID(*),MAIG(*),MAIE(*),MAIL(*),COOR4(*),B4(*),MAIC(*)
     +      ,MAIJ(*)
      REAL MAIK(*),SOLU(*)
      DOUBLE PRECISION DB4(*)
  200 FORMAT(' %% ERREUR TRMNDT : TYPE NON RECONNU :',I6)               #F
  300 FORMAT(' %% ERREUR TRMNDT : LES POINTS NE SONT PAS DES NOEUDS')   #F
  400 FORMAT(' %% ERREUR TRMNDT : L''ELEMENT DE TYPE ',I6,' A ', I6,    #F
     +   ' DEGRES DE LIBERTE ET VOUS VOULEZ TRAITER LE D.L. NUMERO '    #F
     +   ,I6)                                                           #F
  500 FORMAT(' %% ERREUR TRMNDT : LE NOEUD ',I6,' A ',I6,' INCONNUES,', #F
     +         ' ET VOUS VOULEZ VISUALISER L''INCONNUE NUMERO ',I6)     #F
  600 FORMAT(' %% ERREUR TRMNDT : L''INCONNUE ',I6,' DU NOEUD ',I6,     #F
     +       ' NE POSSEDE PAS DE D.L. DE CODE NUMERO ',I6)              #F
C
C 200 FORMAT(' %% ERROR TRMNDT : TYPE NOT KNOWN :',I6)                  #GB
C 300 FORMAT(' %% ERROR TRMNDT : POINTS ARE NOT NODES')                 #GB
C 400 FORMAT(' %% ERROR TRMNDT : TYPE OF ELEMENT ',I6,' WITH ', I6,     #GB
C    +   ' DEGREES OF FREEDOM AND YOU WISH  WORK WITH THE F.D. NUMBER ' #GB
C    +   ,I6)                                                           #GB
C 500 FORMAT(' %% ERROR TRMNDT : THE NODE ',I6,' HAS ',I6,' UNKNOWNS',  #GB
C    +         ' AND YOU WISH SEE THE  UNKNOWN NUMBER ',I6)             #GB
C 600 FORMAT(' %% ERROR TRMNDT : THE  UNKNOWN ',I6,' OF THE NODE ',I6,  #GB
C    +       ' DON''T HAVE F.D. OF CODE NUMBER ',I6)                    #GB
C
      VMAX   = -RINFO('GRAND')
      VMIN   = RINFO('GRAND')
      NUMINC = NDT /100
      NUMMNE = NDT - 100 * NUMINC
      IMPRIM = IINFO('I')
      NDIM   = MAI2(1)
      NTYELM = MAI2(3)
      NOE    = MAI3(2)
      NE     = MAI3(1)
      N1 = 1
      LMAX = 0
C     VERIFICATION SOMMAIRE : SI LES NOEUDS SONT DES SOMMETS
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
C
C    DETERMINATION DU NOMBRE DE D.L ASSOCIE A CHAQUE TYPE DE NOEUD
C     CREATION D'UN TABLEAU
      CALL READRE(1,'LMAN',IAMAX,LMAX,M,NRET)
      CALL AZEROI(1,1,LMAX,M(IAMAX))
      IAD = IAMAX
      DO 6 I = 1 , NTYELM
         IK = MAIG(I) + 1
         DO 5 J = 1 , MAID(I)
           ITYNOE = MAIJ(IK + J)
           NBINCO = MAI5(ITYNOE)
           INUM = 0
           DO 4 K = 1 , ITYNOE - 1
    4         INUM = INUM + MAI5(K)
           NBDL = 0
           DO 3 K = 1 , NBINCO
    3         NBDL = NBDL + MAI7(INUM + K)
           IF (NBDL .LT. NDT) THEN
CCC              WRITE(IMPRIM,400) NTYELM,NBDL,NDT
CCC              STOP
           ENDIF
           M ( IAD ) = MAX(M(IAD),NBDL)
           IAD = IAD + 1
    5    CONTINUE
    6 CONTINUE
C
C     BOUCLE SUR LES ELEMENTS
      CALL READRE(1,'NPTC',IANTPC,3*NOE,M,NRET)
      IFLAG = 1
      IA5 = 1
      DO 9 I=1,NE
         CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA5,NTYE,NDSDE,
     +               NNO,NONO,NPO,NOPO,COOR,NONO,NCGE,IFLAG)
         DO 8 K=1,NNO
           IAD = IANTPC + 3*(NONO(K)-1)
           M(IAD) = NOPO(K)
           M(IAD + 1) = NTYE
           M(IAD + 2) = K
    8    CONTINUE
    9  CONTINUE
      IA = 0
      IF (NTYP .EQ. 2) THEN
C
C     BOUCLE SUR LES NOEUDS
C
        DO 10 I  = 1 , NOE
          IAD  = IANTPC + 3*(I -1)
          NTYE = M(IAD + 1)
          LTYNOE = MAIG(NTYE) + 1
          ITYNOE = MAIJ(LTYNOE + M(IAD+2))
          IANOE = 0
          DO 30 K = 1  ,ITYNOE -1
   30         IANOE = IANOE + MAI5(K)
C
C       VERIFICATION QUE LE NUMERO DE L'INCONNUE EXISTE
C
           NBINCO = MAI5(ITYNOE)
           IF (NUMINC .GT. NBINCO) THEN
             WRITE(IMPRIM,500) I,NBINCO,NUMINC
             STOP
           ENDIF
C
C         RECHERCHE DU NOMBRE DE D.L ASSOCIE A L'INCONNUE
C
          NBDLIN = MAI7(IANOE+NUMINC)
          IAMNEM = 0
          DO 31 K = 1 , IANOE+NUMINC-1
   31        IAMNEM = IAMNEM + MAI7(K)
          DO 32 K1 = 1 , NBDLIN
             IF (MAI8(IAMNEM + K1) .EQ. NUMMNE) GOTO 33
   32     CONTINUE
C
C     CAS OU LE DEGRE DE LIBERTE N'APPARAIT PAS PARTOUT
C         OU IL NI A PAS DE VALEUR ON AFFECTE RINFO('GRAND')
C         A LA SOLUTION
C
          SOLU(I) = RINFO('GRAND')
          WRITE(IMPRIM,600) NUMINC,I,NUMMNE
CC          STOP
          GOTO 35
   33     CONTINUE
          IACOCB = K1
          DO 34 K = 1 , NUMINC -1
   34        IACOCB = IACOCB + MAI7(IANOE+K)
C   ON RECHERCHE LE NDSMT SECOND MEMBRE ET LE D.L ASSOCIE
          IAD1 = IA + (IACOCB -1)*NDSM + NDSMT
          SOLU( I ) = B4(IAD1)
          VMIN = MIN(VMIN,SOLU(I))
          VMAX = MAX(VMAX,SOLU(I))
   35   CONTINUE
C
C     MISE A JOUR DE L'ADRESSE DANS B
C
          INUM = 0
          DO 12 K  = 1 , NTYE -1
   12       INUM = INUM + MAID(K)
          IA = IA + (M(IAMAX + INUM -1 + M(IAD + 2))) * NDSM
   10   CONTINUE
      ELSE IF(NTYP .EQ. 5) THEN
        DO 20 I  = 1 , NOE
          IAD  = IANTPC + 3*(I -1)
          NTYE = M(IAD + 1)
          LTYNOE = MAIG(NTYE) + 1
          ITYNOE = MAIJ(LTYNOE + M(IAD+2))
          IANOE = 0
          DO 40 K = 1  ,ITYNOE -1
   40         IANOE = IANOE + MAI5(K)
C
C       VERIFICATION QUE LE NUMERO DE L'INCONNUE EXISTE
C
           NBINCO = MAI5(ITYNOE)
           IF (NUMINC .GT. NBINCO) THEN
             WRITE(IMPRIM,500) I,NBINCO,NUMINC
             STOP
           ENDIF
C
C         RECHERCHE DU NOMBRE DE D.L ASSOCIE A L'INCONNUE
C
          NBDLIN = MAI7(IANOE+NUMINC)
          IAMNEM = 0
          DO 41 K = 1 , IANOE+NUMINC-1
   41        IAMNEM = IAMNEM + MAI7(K)
          DO 42 K1 = 1 , NBDLIN
             IF (MAI8(IAMNEM + K1) .EQ. NUMMNE) GOTO 43
   42     CONTINUE
C
C     CAS OU LE DEGRE DE LIBERTE N'APPARAIT PAS PARTOUT
C         OU IL NI A PAS DE VALEUR ON AFFECTE RINFO('GRAND')
C         A LA SOLUTION
C
          SOLU(I) = RINFO('GRAND')
          WRITE(IMPRIM,600) NUMINC,I,NUMMNE
CC          STOP
          GOTO 45
   43  CONTINUE
          IACOCB = K1
          DO 44 K = 1 , NUMINC -1
   44        IACOCB = IACOCB + MAI7(IANOE+K)
C   ON RECHERCHE LE NDSMT SECOND MEMBRE ET LE D.L ASSOCIE
          IAD1 = IA + (IACOCB -1)*NDSM + NDSMT
          SOLU( I ) = DB4(IAD1)
          VMIN = MIN(VMIN,SOLU(I))
          VMAX = MAX(VMAX,SOLU(I))
   45   CONTINUE
C
C     MISE A JOUR DE L'ADRESSE DANS B
C
          INUM = 0
          DO 22 K  = 1 , NTYE -1
   22       INUM = INUM + MAID(K)
          IA = IA + (M(IAMAX + INUM -1 + M(IAD + 2)))*NDSM
   20   CONTINUE
      ELSE
       WRITE(IMPRIM,200) NTYP
       STOP
      ENDIF
      CALL TUER('NTCP',M)
      CALL TUER('LMAN',M)
      END
