      SUBROUTINE IMBND0(M,XM,DM,CM,NFMAIL,NIMAIL,NFB,NIB,IMPR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT  : IMPRIMER LE CONTENU D'UNE S.D. B  ( CAS ND = 0 )
C ---    ( VOIR IMB SI ND DIFFERENT DE 0 ) ( NDSM = 1 !!! )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC   TEL 93 74 94 71   
C  D'APRES     : MODULEF  ** INRIA **  1987
C .................................................................
      DOUBLE PRECISION DM(*),DUCAL
      COMPLEX CM(*),CUCAL
      DIMENSION M(*),XM(*),NZTYNO(25),NZMAIL(67)
      COMMON/TRAVA1/NTITRE(20),NX(8),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,NM0A1(15),NMAI5,IAMAI5,LMAI5,NM3AB(48)
      COMMON/ALB/NZB(16)
C      COMMON/ALTYNO/IFIL1(8),IATYN2,IFIL2(5),IATYN4,IFIL3(8),
C     +              IATYN7,LTYN7
C
      EQUIVALENCE(NZMAIL(1),NEMAIL)
      IMPRIM = IINFO('I')
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,900) NTITRE
C
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      IMPRE  = 0
      CALL COTYNO(M,NFMAIL,NIMAIL,NFTYNO,NITYNO,NTATYN)
      CALL INICSD(M,'TYNO',NITYNO,NZTYNO,25,NCTYNO,ICTYNO)
      CALL INICSD(M,'MAIL',NIMAIL,NZMAIL,67,NCMAIL,ICMAIL)
      IMPRE  = IMPR
C     ---   RESTAURATION DE B   ---
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,IACB)
      IAB0  = NZB(3)
      IAB1  = NZB(6)
      IAB2  = NZB(9)
      IAB3  = NZB(12)
      IAB4  = NZB(15)
      IF(NFB .GT. 0) READ(NFB) LE,(M(IAB4+I-1),I=1,LE)
      IMPR1 = IABS(IMPR)
      NTYB  = M(IAB2)
      NOE   = M(IAB2+6)
      NBRTB4 = M(IAB2+7)
C     ---   TABLEAUX 0 ET 1    ---
      IF ( IMPR1 .GE. 2 ) CALL IMTA01(M,M(IAB0),M(IAB1),IMPR1)
C     ---   TABLEAUX 2 ET 3   ---
      CALL IMB23(M(IAB2),M(IAB3),IMPR1)
C
C    TABLEAU NMEM : BOUCLE SUR LE TYPE DE NOEUD
C                   BOUCLE SUR LES INCONNUES VARIATION.
C                   - LES MNEMONIQUES DES D.L. ASSOCIES.
C                   FIN DES 2 BOUCLES.
C    TABLEAU INDI : INDI(K) = SOMME (POUR J = 1,K-1) DES
C                   D.L. ASSOCIES AU J-EM TYPE DE NOEUD.
C    ----------------------------------------------------
      IATYN2 = NZTYNO(9)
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
      IATYN4 = NZTYNO(15)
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
C
      DO 5 NBRE=1,NBRTB4
C
         WRITE (IMPRIM,500) NBRE
         IF ( NBRE .GT. 1  .AND.  NFB .GT. 0 ) READ (NFB) LE,
     +                                         (M(IAB4+K-1),K=1,LE)
      WRITE (IMPRIM,101)
      IATYN7 = NZTYNO(24)
C     ---   SIMPLE PRECISION  --- ( !!!   NDSM = 1 )
      IF (NTYB .EQ. 2) THEN 
         IND = 0
         DO 12 I=1,NOE
            NUTYNO = M(IATYN7 + I - 1)
            MIN    = M(IAINDI + NUTYNO - 1) + 1
            MAX    = M(IAINDI + NUTYNO)
            DO 11 J = MIN , MAX
               IND     = IND + 1
               UCAL   = XM(IAB4+IND-1)
C              DEGRE DE LIBERTE LOCAL ( J2 )
               IF ( ABS(IMPRE) .LE. 5 .AND. I .GT. 10 ) GO TO 10
               J2 = J - MIN + 1
               IF ( J2 .EQ. 1 ) THEN
                  WRITE (IMPRIM,200) I,J2,IND,M(IAMNEM+J-1),UCAL
               ELSE
                  WRITE (IMPRIM,210)   J2,IND,M(IAMNEM+J-1),UCAL
               END IF
   10          CONTINUE
   11       CONTINUE
   12    CONTINUE
C        ---  DOUBLE PRECISION  --- ( !!!   NDSM = 1 )
      ELSE IF (NTYB.EQ.5) THEN 
         IABD4 = (IAB4+1)/2
         IND = 0
         DO 20 I=1,NOE
            NUTYNO = M(IATYN7 + I - 1)
            MIN    = M(IAINDI + NUTYNO -1) + 1
            MAX    = M(IAINDI + NUTYNO)
            DO 19 J = MIN , MAX
               IND     = IND + 1
               DUCAL  = DM(IABD4+IND-1)
               IF ( ABS(IMPRE) .LE. 5 .AND. I .GT. 10 ) GO TO 17
C              DEGRE DE LIBERTE LOCAL ( J2 )
               J2 = J - MIN + 1
               IF ( J2 .EQ. 1 ) THEN
                  WRITE (IMPRIM,300) I,J2,IND,M(IAMNEM+J-1),DUCAL
               ELSE
                  WRITE (IMPRIM,310)   J2,IND,M(IAMNEM+J-1),DUCAL
               END IF
   17          CONTINUE
   19       CONTINUE
   20    CONTINUE
C        ---  COMPLEXE SIMPLE  --- ( !!!   NDSM = 1 )
      ELSE IF (NTYB.EQ.6) THEN 
         IABD4 = (IAB4+1)/2
         IND = 0
         DO 30 I=1,NOE
            NUTYNO = M(IATYN7 + I - 1)
            MIN    = M(IAINDI + NUTYNO -1) + 1
            MAX    = M(IAINDI + NUTYNO)
            DO 39 J = MIN , MAX
               IND     = IND + 1
               CUCAL  = CM(IABD4+IND-1)
               IF ( ABS(IMPRE) .LE. 5 .AND. I .GT. 10 ) GO TO 37
C              DEGRE DE LIBERTE LOCAL ( J2 )
               J2 = J - MIN + 1
               IF ( J2 .EQ. 1 ) THEN
                  WRITE (IMPRIM,400) I,J2,IND,M(IAMNEM+J-1),CUCAL
               ELSE
                  WRITE (IMPRIM,410)   J2,IND,M(IAMNEM+J-1),CUCAL
               END IF
   37          CONTINUE
   39       CONTINUE
   30    CONTINUE
      END IF
      WRITE (IMPRIM,221)
   5  CONTINUE 
C
C 101 FORMAT(/1X,73('-'),/,'| NODE  ','| DL ','| GLOBAL DOF','| MNEMO ',#GB
C    +     '|  SOLUTION '/1X,73('-'))                                   #GB
C 200 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',E15.5)          #GB
C 210 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',E15.5)              #GB
C 221 FORMAT(1X,73('-'))                                                #GB
C 300 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',D15.5)          #GB
C 310 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',D15.5)              #GB
C 400 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |', '(',           #GB
C    +  E15.5,',',E15.5,')')                                            #GB
C 410 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |','(',                #GB
C    + E15.5,',',E15.5,')')                                             #GB
C 500 FORMAT(/' TABLE B4(NDSM,NTDL) NUMBER : ',I6/1X,35('-'))           #GB
C 900 FORMAT(1X,78('&')/' MODULE  IMBND0 : ',20A4/1X,78('&'))           #GB
C                                                                       #GB
C
  101 FORMAT(/1X,73('-'),/,'| NOEUD ','| DL ','| DL GLOBAL ','| MNEMO ',#F
     +     '|  SOLUTION '/1X,73('-'))                                   #F
  200 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',E15.5)          #F
  210 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',E15.5)              #F
  221 FORMAT(1X,73('-'))                                                #F
  300 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |',D15.5)          #F
  310 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |',D15.5)              #F
  400 FORMAT('|',I6,' | ',I2,' | ',I6,'    | ',A4,'  |', '(',           #F
     +  E15.5,',',E15.5,')')                                            #F
  410 FORMAT(7X,' | ',I2,' | ',I6,'    | ',A4,'  |','(',                #F
     + E15.5,',',E15.5,')')                                             #F
  500 FORMAT(/' TABLEAU B4(NDSM,NTDL) NUMERO : ',I6/1X,37('-'))         #F
  900 FORMAT(1X,78('&')/' MODULE  IMBND0 : ',20A4/1X,78('&'))           #F
C
      END
