      SUBROUTINE NORME (M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFB,NIB,
     +   NFBS,NIBS,INDICB,NSM,FONINT,SOLEX,DSOLEX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : IMPRIMER LA SOLUTION EXACTE, LA SOLUTION CALCULEE,
C    ---    LES DIFFERENCES ABSOLUES ET RELATIVES ENTRE ELLES,
C           LES ERREURS L1,L2 ET MAX
C ..................................................................
C    PARAMETRES  :
C    ----------
C     M,XM,DM    : TABLEAU DE TRAVAIL
C     NF(NI)SD   : S.D. MAIL , COOR , B ( LA SOLUTION CALCULEE )
C     LA SOLUTION EXACTE EST CONNUE ET DONNEE PAR LA FONCTION:
C     SOLEX(J,X,Y,Z)  : J  NUMERO DU D.L.  X,Y,Z  COORDONNEES
C     DSOLEX(J,X,Y,Z) : IDEM SI PROBLEME EN DOUBLE PRECISION
C     INDICB     : = 1 ON STOKE L'ERREUR
C                  SINON  ON NE STOKE PAS L'ERREUR
C     NF(NI)BS   : ETIQUETTE DE LA S.D B DE SORTIE OU EST STOKEE
C                 LA DIFFERENCE DE L'ERREUR,L'ERREUR CALCULEE EN NORME 2
C                 LA SOLUTION EXACTE ILS SONT STOKES DANS TROIS
C                 TABLEAUX DIFFERENTS
C     NSM        : NUMERO DU CAS DE CHARGE A TRAITER
C ..................................................................
C    PROGRAMMEUR : MODULEF  ** INRIA **  1982
C  .................................................................
      DOUBLE PRECISION NORM2,DU,DDIFF,DSOLEX,DM(*),DSQRT,
     +   DIFRE,NORMTC,NORMT2,NORL1T,DUCAL,DSUP,NRSUPT
      DIMENSION M(*),XM(*)
      DIMENSION NZTYNO(25),NZMAIL(67),NZCOOS(16)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NX(8),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,NM0A1(15),NMAI5,IAMAI5,LMAI5,NM3AB(48)
      COMMON/ALCOOR/NZCOOR(14),IACOO4,LCOO4
      COMMON/ALB/NZB(16)
      COMMON/ALTYNO/IFIL1(8),IATYN2,IFIL2(5),IATYN4,IFIL3(8),
     +              IATYN7,LTYN7
      EQUIVALENCE(NZTYNO,IFIL1),(NEMAIL,NZMAIL(1)),(NZCOOR(1),NZCOOS(1))
      LOGICAL FONINT
      EXTERNAL SOLEX,DSOLEX
C
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,900) NTITRE
      NFCOOS = 0
      NICOOS = NICOOR+1
      NTCOOS = 0
      IMPRES = IMPRE
      IMPRE  = 0
      CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCOOS,NICOOS,NTCOOS)
      CALL SDREST(M,'COOR',NFCOOS,NICOOS,NZCOOS,16,NCCOOS,ICCOOS)
      NFMAI = 0
      CALL SDREST(M,'MAIL',NFMAI,NIMAIL,NZMAIL,67,NCMAIL,ICMAIL)
C
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      CALL COTYNO(M,NFMAI,NIMAIL,NFTYNO,NITYNO,NTATYN)
      CALL INICSD(M,'TYNO',NITYNO,NZTYNO,25,NCTYNO,ICTYNO)
      IMPRE  = IMPRES
C
C    RESTAURATION DE B
C    -----------------
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,IACB)
      IAB4  = NZB(15)
      IAB2  = NZB(9)
      IF(NFB .GT. 0) READ(NFB) LE,(M(IAB4+I-1),I=1,LE)
      NTYB  = M(IAB2)
      NOE   = M(IAB2+6)
      NDSM  = M(IAB2+2)
      NDIM  = M(NZCOOR(9)+2)
      NTDL  = M(IAB2+9)
      IF(NDSM.NE.1)THEN
         CALL TYPMOT(NTYB,NBREMO)
         LE = NTDL*NBREMO
         IADR = IAB4
         IAB4 = 0
         CALL READRE(NTYB,'NTB4',IAB4,LE,M,NSORTI)
         IF(NTYB.EQ.2)THEN
           DO 25 I=1,NTDL
           XM(IAB4+I-1) = XM(IADR + NDSM*(I-1) + NSM -1)
  25       CONTINUE
         ELSE
           IADRD =(IADR+1)/2
           IABD4 =(IAB4+1)/2
           DO 26 I=1,NTDL
           DM(IABD4+I-1) = DM(IADRD + NDSM*(I-1) + NSM -1)
  26       CONTINUE
         ENDIF
      ENDIF
C
C    TABLEAU NMEM : BOUCLE SUR LE TYPE DE NOEUD
C                   BOUCLE SUR LES INCONNUES VARIATION.
C                   - LES MNEMONIQUES DES D.L. ASSOCIES.
C                   FIN DES 2 BOUCLES.
C    TABLEAU INDI : INDI(K) = SOMME (POUR J = 1,K-1) DES
C                   D.L. ASSOCIES AU J-EM TYPE DE NOEUD.
C    ----------------------------------------------------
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
      IAISUP = 0
      IANORM = 0
      IANOM1 = 0
      IANOL1 = 0
      IANOSU = 0
      NDLSO2 = 2*NDLSOM
      CALL READRE(1,'ISUP',IAISUP,NDLSOM,M,NSORTI)
      CALL READRE(5,'NORM',IANORM,NDLSO2,M,NSORTI)
      CALL READRE(5,'NOM1',IANOM1,NDLSO2,M,NSORTI)
      CALL READRE(5,'NOL1',IANOL1,NDLSO2,M,NSORTI)
      CALL READRE(5,'NOSU',IANOSU,NDLSO2,M,NSORTI)
      IF (INDICB .EQ. 1) THEN
C
C       ON STOCKE L'ERREUR
C
        CALL TYPMOT(NTYB,NBREMO)
        LONGER = NBREMO * 3 * NOE * NDLMAX
        CALL READRE(NTYB,'ERRE',IAERRE,LONGER,M,NSORTI)
        IF (NTYB .EQ. 5) THEN
           IAERR1 =( IAERRE+1) / 2
        ELSE
           IAERR1 = IAERRE
        ENDIF
        IACALC = IAERR1 + NOE*NDLMAX
        IASOLU = IACALC + NOE*NDLMAX
       ENDIF
      DO 5 I = 1,NDLSOM
         DM((IANORM + 1)/2 + I - 1) = 0.D0
         DM((IANOM1 + 1)/2 + I - 1) = 0.D0
         DM((IANOL1 + 1)/2 + I - 1) = 0.D0
         DM((IANOSU + 1)/2 + I - 1) = 0.D0
         M(IAISUP + I - 1)          = 1
    5 CONTINUE
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,101)
      ELSE
         WRITE (IMPRIM,100)
      END IF
      IF(NTYB .EQ. 5) GO TO 13
C
C  --    SIMPLE PRECISION  --
C
      IND = 0
      DO 12 I=1,NOE
         NUTYNO = M(IATYN7 + I - 1)
         MIN    = M(IAINDI + NUTYNO - 1) + 1
         MAX    = M(IAINDI + NUTYNO)
         DO 11 J = MIN , MAX
            IND     = IND + 1
            IA4DIM = IACOO4+NDIM*(I-1)
            IF (FONINT) THEN
               U      = SOLEX1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            ELSE
               U      = SOLEX(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            END IF
            UCAL   = XM(IAB4+IND-1)
            DIFF   = U-UCAL
            DIFR   = 0.
            DIFRU  = 100.
            IF(ABS(U) .LE. 1.E-7) GO TO 7
            DIFR   = DIFF / U
            IF ( ABS(DIFR) .LE. 1.E+03 ) GO TO 6
            DIFR   = 0.
            GO TO 7
    6       DIFRU = 100. * UCAL / U
    7       IF ( ABS(U) .LE. 1.E-7 .AND. ABS(UCAL).GT.1.E-7) DIFRU=0.0
            IF (INDICB  .EQ. 1) THEN
               LL = NDLMAX*(I-1) + J - 1
               IAD1 = IAERR1 + LL
               XM(IAD1) = DIFF
               IAD1 = IACALC + LL
               IF (ABS(DIFR) .LT. 1.D-15) THEN
                  XM(IAD1)=ABS(DIFF)
               ELSE
                  XM(IAD1) = ABS(DIFR)
               ENDIF
               IAD1 = IASOLU + LL
               XM(IAD1) = U
             ENDIF
            IF ( ABS(IMPRE) .LE. 5 .AND. I .GT. 5 ) GO TO 8
C          DEGRE DE LIBERTE LOCAL ( J2 )
            J2 = J - MIN + 1
            IF (J2.NE.1) GO TO 8
            IF ( IMPRE .GT. 0 ) THEN
               WRITE (IMPRIM,201) I,J2,IND,M(IAMNEM+J-1),U,UCAL,DIFRU
            ELSE
               WRITE (IMPRIM,200) I,J2,IND,M(IAMNEM+J-1),U,UCAL,DIFF,
     +                            DIFR,DIFRU
            END IF
            GO TO 9
    8       IF ( IMPRE .GT. 0 ) THEN
               WRITE (IMPRIM,211) J2,IND,M(IAMNEM+J-1),U,UCAL,DIFRU
            ELSE
               WRITE (IMPRIM,210) J2,IND,M(IAMNEM+J-1),U,UCAL,DIFF,
     +                            DIFR,DIFRU
            END IF
    9       DM((IANORM+1)/2+J-1) = DM((IANORM+1)/2+J-1)
     +                           + DBLE(DIFF)*DBLE(DIFF)
            DM((IANOM1+1)/2 + J - 1) = DM((IANOM1+1)/2+J-1)
     +                               + DBLE(U)*DBLE(U)
            DSUP     = DBLE(ABS(DIFR))
            IF(DM((IANOSU+1)/2 + J - 1) .GE. DSUP) GO TO 10
            M(IAISUP + J - 1)   = I
            DM((IANOSU+1)/2 + J - 1) = DSUP
   10      DM((IANOL1+1)/2 + J - 1) = DM((IANOL1+1)/2 + J - 1)+DSUP
   11    CONTINUE
   12 CONTINUE
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,221)
      ELSE
         WRITE (IMPRIM,220)
      END IF
      GO TO 21
C
C  --  DOUBLE PRECISION  --
C
   13 IABD4 = (IAB4+1)/2
      IND = 0
      DO 20 I=1,NOE
         NUTYNO = M(IATYN7 + I - 1)
         MIN    = M(IAINDI + NUTYNO -1) + 1
         MAX    = M(IAINDI + NUTYNO)
         DO 19 J = MIN , MAX
            IND     = IND + 1
            IA4DIM = IACOO4+NDIM*(I-1)
            IF (FONINT) THEN
               DU     = SOLEX1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            ELSE
               DU     = DSOLEX(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            END IF
            DUCAL  = DM(IABD4+IND-1)
            DDIFF  = DU-DUCAL
            NORM2  = 0.D0
            DIFRE  = 100.D0
            IF(DABS(DU) .LE. 1.D-15) GOTO 15
            NORM2  = DDIFF / DU
            IF ( DABS(NORM2) .LE. 1.D+03) GO TO 14
            NORM2  = 0.D0
            GO TO 15
   14       DIFRE = 100.D0  * DUCAL / DU
   15       IF (DABS(DU).LE.1.D-15 .AND. DABS(DUCAL) .GT. 1.D-15)
     +                     DIFRE = 0.D0
            IF (INDICB  .EQ. 1) THEN
               LL = NDLMAX*(I-1) + J - 1
               IAD1 = IAERR1 + LL
               DM(IAD1) = DDIFF
               IAD1 = IACALC + LL
               IF (ABS(NORM2) .LT. 1.D-15) THEN
                  DM(IAD1)=ABS(DDIFF)
               ELSE
                  DM(IAD1) = ABS(NORM2)
               ENDIF
               IAD1 = IASOLU + LL
               DM(IAD1) = DU
             ENDIF
            IF ( ABS(IMPRE) .LE. 5 .AND. I .GT. 5 ) GO TO 17
C          DEGRE DE LIBERTE LOCAL ( J2 )
            J2 = J - MIN + 1
            IF (J2.NE.1) GO TO 16
            IF ( IMPRE .GT. 0 ) THEN
               WRITE (IMPRIM,301) I,J2,IND,M(IAMNEM+J-1),DU,DUCAL,DIFRE
            ELSE
               WRITE (IMPRIM,300) I,J2,IND,M(IAMNEM+J-1),DU,DUCAL,DDIFF,
     +                            NORM2,DIFRE
            END IF
            GO TO 17
   16       IF ( IMPRE .GT. 0 ) THEN
               WRITE (IMPRIM,311) J2,IND,M(IAMNEM+J-1),DU,DUCAL,DIFRE
            ELSE
               WRITE (IMPRIM,310) J2,IND,M(IAMNEM+J-1),DU,DUCAL,DDIFF,
     +                            NORM2,DIFRE
            END IF
   17       DM((IANORM+1)/2 + J -1) = DM((IANORM+1)/2 + J -1)
     +                              + DDIFF*DDIFF
            DM((IANOM1+1)/2 + J - 1)= DM((IANOM1+1)/2 + J - 1)+DU*DU
            DSUP    = DABS(NORM2)
            IF(DM((IANOSU+1)/2 + J - 1) .GE. DSUP) GO TO 18
            M(IAISUP + J - 1)   = I
            DM((IANOSU+1)/2 + J - 1) = DSUP
   18       DM((IANOL1+1)/2 + J - 1) = DM((IANOL1+1)/2 + J - 1)+DSUP
   19    CONTINUE
   20 CONTINUE
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,221)
      ELSE
         WRITE (IMPRIM,220)
      END IF
   21 CONTINUE
C  --       --------------------------------       --
C  --        CALCUL DES DIFFERENTES NORMES         --
C  --       --------------------------------       --
      IF (INDICB .EQ. 1) THEN
        LE  = NBREMO*NDLMAX*NOE
        LB4 = LE*3
        NZB(16)=LB4
        M(IAB2+2)=3
        M(IAB2+7)=1
        CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCB,IACB,NMOBS)
        IF (NTYB .EQ. 5) THEN
         WRITE(NFBS)LB4 ,(DM(IAERR1+I),DM(IACALC+I),DM(IASOLU+I),
     +   I = 0 , (LE- 1)/2)
        ELSE
         WRITE(NFBS)LB4,(XM(IAERR1+I),XM(IACALC+I),XM(IASOLU+I),
     +   I = 0 , LE-1 )
        ENDIF
      CALL TUER('ERRE',M)
      ENDIF
      NRSUPT = 0.D0
      NORL1T = 0.D0
      NORMTC = 0.D0
      NORMT2 = 0.D0
      CALL IMMAIL(M,NFMAI,NIMAIL,3)
      WRITE (IMPRIM,400)
      DO 24 I=1,NDLSOM
         NORMTC  = NORMTC+DM((IANORM+1)/2 + I - 1)
         DM((IANORM+1)/2 + I - 1) = DSQRT(DM((IANORM+1)/2 + I - 1))
         NORMT2  = NORMT2+DM((IANOM1+1)/2 + I - 1)
         DM((IANOM1+1)/2 + I - 1) = DSQRT(DM((IANOM1+1)/2 + I - 1))
         IF(NRSUPT .GE. DM((IANOSU+1)/2 + I - 1)) GO TO 22
         NRSUPT  = DM((IANOSU+1)/2 + I - 1)
         ISUPT   = I
         DM((IANOL1+1)/2 + I - 1)=DM((IANOL1+1)/2+I-1)/DBLE(FLOAT(NOE))
   22    NORL1T=NORL1T+DM((IANOL1+1)/2 + I - 1)
         NORM2 = 0.D0
         IF(DM((IANOM1+1)/2 + I - 1) .GT. 1.D-15)
     +          NORM2=DM((IANORM+1)/2 + I - 1)/DM((IANOM1+1)/2 + I - 1)
         WRITE (IMPRIM,500) I,DM((IANORM+1)/2+I-1),NORM2,
     +   DM((IANOM1+1)/2+I-1),
     +      DM((IANOL1+1)/2 + I - 1),DM((IANOSU+1)/2+I-1),M(IAISUP+I-1)
         ISUPC = NDIM*(M(IAISUP + I -1)-1) + IACOO4
         IF ( NDIM .EQ. 3) GO TO 23
         WRITE (IMPRIM,600) XM(ISUPC),XM(ISUPC+1)
         GO TO 24
   23    WRITE (IMPRIM,700) XM(ISUPC),XM(ISUPC+1),XM(ISUPC+2)
   24 CONTINUE
      IF(NDLSOM .EQ. 1) RETURN
      NORMTC = DSQRT(NORMTC)
      NORMT2 = DSQRT(NORMT2)
      NORM2  = NORMTC/NORMT2
      WRITE (IMPRIM,800) NORMTC,NORM2,NORMT2,NORL1T
      WRITE (IMPRIM,810) NRSUPT,ISUPT
C
C 100 FORMAT(106('-'),/,'| NODE  ','| DOF','| GLOBAL DOF','| MNEMO ',   #GB
C    +       '|  EXACT SOL    ','| CALCULATED SOL ','|  DIFFERENCE    ',#GB
C    +       '| RELATIVE DIFF ','|  %   |',/,106('-'))                  #GB
C 101 FORMAT(1X,73('-'),/,'| NODE  ','| DOF','| GLOBAL DOF','| MNEMO ', #GB
C    +     '|  EXACT SOL     ','| CALCULATED SOL ','|  %   |',          #GB
C    +     /1X,73('-'))                                                 #GB
C 200 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #GB
C    +        E15.5,E15.5,E15.5,2X,E15.5,'  | ',F4.0,' |')              #GB
C 201 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #GB
C    +        E15.5,E15.5,'  | ',F4.0,' |')                             #GB
C 210 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #GB
C    +        E15.5,E15.5,E15.5,2X,E15.5,'  | ',F4.0,' |')              #GB
C 211 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #GB
C    +        E15.5,E15.5,'  | ',F4.0,' |')                             #GB
C 220 FORMAT(106('-'))                                                  #GB
C 221 FORMAT(1X,73('-'))                                                #GB
C 300 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #GB
C    +        D15.5,D15.5,D15.5,2X,D15.5,'  | ',F4.0,' |')              #GB
C 301 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #GB
C    +        D15.5,D15.5,'  | ',F4.0,' |')                             #GB
C 310 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #GB
C    +        D15.5,D15.5,D15.5,2X,D15.5,'  | ',F4.0,' |')              #GB
C 311 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #GB
C    +        D15.5,D15.5,'  | ',F4.0,' |')                             #GB
C 400 FORMAT(//1X,'DOF',1X,' ERROR      ',2X,' ERROR      ',2X,         #GB
C    +            ' NORM      ',2X,'  ERROR      ',2X,' ERROR     AT NOD#GB
C    +E '/5X,' ABSOLUTE L2',2X,' RELATIVE L2 ',1X,' L2 SOLUTION ',      #GB
C    +'  RELATIVE L1 ',1X,' MAXIMUM ')                                  #GB
C 500 FORMAT(/I3,T5,1X,D12.5,2X,D12.5,2X,D12.5,2X,D12.5,2X,D12.5,I6)    #GB
C 600 FORMAT(/T50,'X = ',G14.6,'  Y = ',G14.6)                          #GB
C 700 FORMAT(/T35,'X = ',G14.6,'  Y = ',G14.6,'  Z = ',G14.6)           #GB
C 800 FORMAT(/1X,'TOTAL '/2X,4(2X,D12.5))                               #GB
C 810 FORMAT(/5X,' ERROR MAXIMUM (RELATIVE)  :',5X,D12.5,5X,            #GB
C    +' AT D.O.F.',I3)                                                  #GB
C 900 FORMAT(1X,78('&')/' MODULE  NORME : ',20A4/1X,78('&'))            #GB
C
  100 FORMAT(106('-'),/,'| NOEUD ','| DL ','| DL GLOBAL ','| MNEMO ',   #F
     +       '|  SOL EXACTE   ','| SOL CALCULEE  ','|  DIFFERENCE    ', #F
     +       '| DIFF RELATIVE ','|  %   |',/,106('-'))                  #F
  101 FORMAT(1X,73('-'),/,'| NOEUD ','| DL ','| DL GLOBAL ','| MNEMO ', #F
     +     '|  SOL EXACTE    ','| SOL CALCULEE  ','|  %   |'/1X,73('-'))#F
  200 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #F
     +        E15.5,E15.5,E15.5,2X,E15.5,'  | ',F4.0,' |')              #F
  201 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #F
     +        E15.5,E15.5,'  | ',F4.0,' |')                             #F
  210 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #F
     +        E15.5,E15.5,E15.5,2X,E15.5,'  | ',F4.0,' |')              #F
  211 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #F
     +        E15.5,E15.5,'  | ',F4.0,' |')                             #F
  220 FORMAT(106('-'))                                                  #F
  221 FORMAT(1X,73('-'))                                                #F
  300 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #F
     +        D15.5,D15.5,D15.5,2X,D15.5,'  | ',F4.0,' |')              #F
  301 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',                #F
     +        D15.5,D15.5,'  | ',F4.0,' |')                             #F
  310 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #F
     +        D15.5,D15.5,D15.5,2X,D15.5,'  | ',F4.0,' |')              #F
  311 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',                    #F
     +        D15.5,D15.5,'  | ',F4.0,' |')                             #F
  400 FORMAT(//1X,'DL',2X,' ERREUR     ',2X,' ERREUR     ',2X,          #F
     +            ' NORME     ',2X,'  ERREUR     ',2X,' ERREUR    AU NOE#F
     +UD'/5X,' ABSOLUE L2 ',2X,' RELATIVE L2 ',1X,' L2 SOLUTION ',      #F
     +'  RELATIVE L1 ',1X,' MAXIMUM ')                                  #F
  500 FORMAT(/I3,T5,1X,D12.5,2X,D12.5,2X,D12.5,2X,D12.5,2X,D12.5,I6)    #F
  600 FORMAT(/T50,'X = ',G14.6,'  Y = ',G14.6)                          #F
  700 FORMAT(/T35,'X = ',G14.6,'  Y = ',G14.6,'  Z = ',G14.6)           #F
  800 FORMAT(/1X,'TOTAL '/2X,4(2X,D12.5))                               #F
  810 FORMAT(/5X,' ERREUR MAXIMUM (RELATIVE) :',5X,D12.5,5X,            #F
     +' ATTEINTE AU  D.L.',I3)                                          #F
  900 FORMAT(1X,78('&')/' MODULE  NORME : ',20A4/1X,78('&'))            #F
C
      END
