      SUBROUTINE TRMCND(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAIC,MAID,MAIE,MAIG
     +         ,MAIJ,MAIK,MAIL,B4,DB4,COOR4,COORD,RAPORT,NTYP,NDSM,
     +          NDSMT)
C **********************************************************************
C    BUT :    REMPLIR LE TABLEAU DES COORDONNES PLUS LA DEFORMEE DANS LE
C    ----                CAS ND = 0
C
C **********************************************************************
C    EN ENTREE :
C    ----------
C            MAI(2 3 5 6 7 8 C D E G J K L) : TABLEAU DE LA S.D MAIL
C                                       VOIR DOC NUMERO 2
C            B4 ,DB4 : TABLEAU B4 DE LA S.D B EN SIMPLE OU DOUBLE
C                          PRECISION
C            COOR4   : TABLEAU NUMERO 4 DE LA S.D  COOR
C            RAPORT  : COEFFICIENT DE DEFORMATION
C            NTYP    : TYPE DE LA S.D B
C            NDSM , NDSMT : NOMBRE DE CAS DE CHARGE ET CAS CONSIDERER
C   EN SORTIE :
C   ----------
C             COORD  :  = COOR4 + RAPORT * B4 (OU DB4 SUIVANT LE TYPE)
C   LIMITE D'UTILISATION:
C  ----------------------    LES SOMMETS SONT DES NOEUDS
C                            LES D.L RELATIFS AUX DEPLACEMENTS SONT LES
C                             PREMIERS DE CHAQUE INCONNUE VARIATIONNELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           B. MULLER     INRIA FEVRIER 87
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C **********************************************************************
      DIMENSION NOPO(20),NONO(20),COOR(60)
      DIMENSION M(*),MAI2(*),MAI3(*),MAI5(*),MAI6(*),MAI7(*),MAID(*)
     +      ,MAIG(*),MAIE(*),MAIL(*),COOR4(*),COORD(*),B4(*),MAIC(*)
     +      ,MAIJ(*)
      REAL MAIK(*)
      DOUBLE PRECISION DB4(*)
  200 FORMAT(' **ERREUR TRMCND : TYPE NON RECONNU :',I6)                #F
  300 FORMAT(' **ERREUR TRMCND : LES POINTS NE SONT PAS DES NOEUDS')    #F
C
C 200 FORMAT(' **ERROR TRMCND : TYPE NOT KNOWN :',I6)                   #GB
C 300 FORMAT(' **ERROR TRMCND : POINTS ARE NOT NODES')                  #GB
C
      IMPRIM = IINFO('I')
      NDIM   = MAI2(1)
      NTYELM = MAI2(3)
      NOE    = MAI3(2)
      NE     = MAI3(1)
      N1 = 1
      LMAX = 0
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
      CALL READRE(1,'LMAN',IAMAX,LMAX,M,NRET)
      CALL AZEROI(1,1,LMAX,M(IAMAX))
      IAD = IAMAX
      DO 6 I = 1 , NTYELM
         IK = MAIG(I) + 1
C
C        BOUCLE SUR LE NOMBRE DE NOEUDS DU IEME TYPE D'ELEMENT
C         ON CHERCHE LE TYPE DU JEME NOEUD
         DO 5 J = 1 , MAID(I)
           ITYNOE = MAIJ(IK + J)
           NBINCO = MAI5(ITYNOE)
           INUM = 0
C
C          POUR CHAQUE NOEUD ON DETERMINE LE NOMBRE D'INCONNUE ASSOCIEE
C
           DO 4 K = 1 , ITYNOE - 1
    4         INUM = INUM + MAI5(K)
           NBDL = 0
           DO 3 K = 1 , NBINCO
    3         NBDL = NBDL + MAI7(INUM + K)
           M ( IAD ) = MAX(M(IAD),NBDL)
           IAD = IAD + 1
    5    CONTINUE
    6 CONTINUE
C
C     BOUCLE SUR LES ELEMENTS
      CALL READRE(1,'NPTC',IANTPC,3*NOE,M,NRET)
C     TABLEAU DE SECURITE POUR LES ELEMENTS COURBES
      CALL READRE(1,'NPT1',IANTP1,NOE,M,NRET)
      DO  40 I = 0 , 3*NOE-1
        M(IANTPC + I ) = 0
   40 CONTINUE
      IFLAG = 1
      IA5 = 1
        DO 9 I=1,NE
           CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA5,NTYE,NDSDE,
     +               NNO,NONO,NPO,NOPO,COOR,NONO,NCGE,IFLAG)
           DO 8 K=1,NPO
             IAD = IANTPC + 3*(NONO(K)-1)
             IF (M(IAD) .EQ. NOPO(K)) GOTO 8
             IF (M(IAD) .NE. 0 .AND. M(IAD) .NE. -1 ) THEN
C      TABLEAU DU DOUBLE POINT
               IAD1 = IANTP1 + (NONO(K)-1)
               M(IAD1) = NOPO(K)
               M(IAD) = -M(IAD)
              ELSE
               M(IAD) = NOPO(K)
               M(IAD + 1) = NTYE
               M(IAD + 2) = K
              ENDIF
    8      CONTINUE
           DO 7 K=NPO+1,NNO
             IAD = IANTPC + 3*(NONO(K)-1)
             IF (M(IAD) .NE. 0) GOTO 7
             M(IAD) = -1
             M(IAD + 1) = NTYE
             M(IAD + 2) = K
    7      CONTINUE
    9    CONTINUE
        IA = 0
      IF (NTYP .EQ. 2) THEN
        DO 10 I  = 1 , NOE
          IAD  = IANTPC + 3*(I -1)
          NTYE = M(IAD + 1)
          IF (M(IAD) .NE. -1) THEN
           LTYNOE = MAIG(NTYE) + 1
           ITYNOE = MAIJ(LTYNOE + M(IAD+2))
           IANOE = 0
           DO 11 K = 1  ,ITYNOE -1
   11         IANOE = IANOE + MAI5(K)
           IACOCB = 1
C
C         ON CHARGE LE PREMIER D.L DE CHAQUE INCONNUE VARIATIONNELLE
C
           IF (M(IAD) .GE.0) THEN
             DO 13 K = 1 , NDIM
                IAD1 = NDIM*(M(IAD) -1) + K
                IA1  = IA + (IACOCB -1)* NDSM + NDSMT
                COORD( IAD1 ) = COOR4(IAD1) + RAPORT * B4(IA1)
                IACOCB = IACOCB + MAI7(IANOE + K)
   13         CONTINUE
            ELSE
              DO 14 K = 1 , NDIM
                IAD1 = NDIM*(ABS(M(IAD)) -1) + K
                IAD2 = NDIM*(M(IANTP1 + I -1) -1) + K
                IA1  = IA + (IACOCB -1)* NDSM + NDSMT
                COORD( IAD1 ) = COOR4(IAD1) + RAPORT * B4(IA1)
                COORD( IAD2 ) = COOR4(IAD2) + RAPORT * B4(IA1)
                IACOCB = IACOCB + MAI7(IANOE + K)
   14          CONTINUE
             ENDIF
          ENDIF
C
C     MISE A JOUR DE L'ADRESSE DANS B
C
          INUM = 0
          DO 12 K  = 1 , NTYE -1
   12       INUM = INUM + MAID(I)
          IA = IA + (M(IAMAX + INUM -1 + M(IAD + 2)) ) * NDSM
   10   CONTINUE
      ELSE IF(NTYP .EQ. 5) THEN
        DO 20 I  = 1 , NOE
          IAD  = IANTPC + 3*(I -1)
          NTYE = M(IAD + 1)
          IF (M(IAD) .NE. -1) THEN
C
C       C'EST UN POINT LES DEUX PREMIERS D.L REPRESENTE LA DIMENSION
C
           LTYNOE = MAIG(NTYE) + 1
           ITYNOE = MAIJ(LTYNOE + M(IAD+2))
           IANOE = 0
           DO 30 K = 1  ,ITYNOE -1
   30         IANOE = IANOE + MAI5(K)
           IACOCB = 1
           IF (M(IAD) .GE. 0) THEN
             DO 23 K = 1 , NDIM
               IA1  = IA + (IACOCB -1)* NDSM + NDSMT
               IAD1 = NDIM*(M(IAD) -1) + K
               COORD( IAD1 ) = COOR4(IAD1) + RAPORT * DB4(IA1 )
               IACOCB = IACOCB + MAI7(IANOE + K)
   23         CONTINUE
           ELSE
              DO 24 K = 1 , NDIM
                IAD1 = NDIM*(ABS(M(IAD)) -1) + K
                IAD2 = NDIM*(M(IANTP1 + I -1) -1) + K
                IA1  = IA + (IACOCB -1)* NDSM + NDSMT
                COORD( IAD1 ) = COOR4(IAD1) + RAPORT * DB4(IA1)
                COORD( IAD2 ) = COOR4(IAD2) + RAPORT * DB4(IA1)
                IACOCB = IACOCB + MAI7(IANOE + K)
   24          CONTINUE
            ENDIF
          ENDIF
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
      CALL TUER('NTC1',M)
      CALL TUER('LMAN',M)
      END
