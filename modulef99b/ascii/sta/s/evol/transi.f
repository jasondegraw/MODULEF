      SUBROUTINE TRANSI(M,XM,NFMUAM,NIMUAM,NFU0,NIU0,NFB,NIB,
     +           NFVVPR,NIVVPR,INDF,MOPT,MINT,IOPT,NPAS,NDSM,DELTAT,
     +           XI,NFBS,NIBS,FONINT,TEMPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESOLUTION D UN PROBLEME D EVOLUTION PAR LA METHODE
C  ---   DE SUPERPOSITION DES MODES DE FREQUENCE PROPRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M     : SUPER TABLEAU
C  NF(NI)SD : NUMERO DE FICHIER ET NIVEAU DE : MUA (MASSE)
C             B ( SOLUTION T = 0 ) , B1 ( DERIVEE T = 0 )
C             B ( SECOND MEMBRE ) , VVPR ( RIGIDITE BASE DE LA MASSE )
C             B ( SOLUTION(S) )
C  INDF     :  0 SECOND MEMBRE PROPORTIONNELS AU TEMPS VIA FUNCTION
C              1 SINON
C  MOPT     : 0 PROBLEME PARABOLIQUE ( 1 ORDRE )
C             1 PROBLEME HYPERBOLIQUE ( 2 ORDRE )
C             2 PROBLEME GENERALISE
C  MINT     : 0 FORMULE DES TRAPEZES
C             1 FORMULE DE SIMPSON
C             2,3,4,5 FORMULE DE GAUSS A 2,3,4,5 POINTS
C  IOPT     : 0 SOLUTION AU DERNIER PAS DE TEMPS
C             1 SOLUTION A CHAQUE PAS DE TEMPS
C  NPAS     : NOMBRE DE PAS DE TEMPS
C  NDSM     : NOMBRE DE CAS DE CHARGE
C  DELTAT       : VALEUR DU PAS DE TEMPS
C  XI       : TABLEAU DES COEFFICIENTS D AMORTISSEMENT POUR CHAQUE
C             MODE DE FREQUENCE PROPRE (CAS OU MOPT=2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HERMELINE ( REVU PAR PL GEORGE )
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),NZMUA(19),NZB(16),NZVVPR(16),XI(*)
      DIMENSION P2(2),P3(3),P4(4),P5(5),X2(2),X3(3),X4(4),X5(5),
     +          P(5),X(5)
      LOGICAL FONINT
      EXTERNAL TEMPS
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFILLE(3)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALVVPR/NEVVPR,NVVP0,IAVVP0,LVVP0,NVVP1,IAVVP1,LVVP1,
     +                     NVVP2,IAVVP2,LVVP2,NVVP3,IAVVP3,LVVP3,
     +                     NVVP4,IAVVP4,LVVP4
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEB,NZB(1)),(NEVVPR,NZVVPR(1))
C
      DATA P2/0.5,0.5/
      DATA X2/0.2113249,0.7886751/
      DATA P3/0.2777777,0.4444444,0.2777777/
      DATA X3/0.1127017,0.5,0.8872983/
      DATA P4/0.1739274,0.3260725,0.3260725,0.1739274/
      DATA X4/0.0694319,0.3300095,0.6699905,0.9305681/
      DATA P5/0.1184634,0.2393143,0.2844444,0.2393143,0.1184634/
      DATA X5/0.0469101,0.2307654,0.5,0.7692346,0.9530899/
C
 1000 FORMAT(/1X,78('&')/' MODULE TRANSI :',20A4/1X,78('&')/)
 2000 FORMAT(/1X,78('&')/' FIN DU MODULE TRANSI'/1X,78('&')/)
   81 FORMAT(' PAS DE TEMPS              (DELTAT) : ',G15.7/
     +       ' NOMBRE DE PAS               (NPAS) : ',I6/
     +       ' DEPENDANCE DU SECOND MEMBRE (INDF) : ',I6/
     +       ' NOMBRE DE CAS DE CHARGE     (NDSM) : ',I6/
     +       ' TYPE DU PROBLEME            (MOPT) : ',I6/
     +       ' OPTION DE QUADRATURE        (MINT) : ',I6)
   23 FORMAT(' %% ERREUR TRANSI : PLUSIEURS S.D. B DE MEME NIVEAU')
  499 FORMAT(/' VALEURS DE LA FONCTION DU TEMPS    : '/5(1X,E14.7))
   77 FORMAT(/' ** CAS DE CHARGE NUMERO : ',I6)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1000) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,81) DELTAT,NPAS,INDF,NDSM,MOPT,
     +                    MINT
      IF ( MINT .EQ. 2) THEN
C      ++++++++++++++++++++++++++++++++++++++++
C      ADRESSAGE DE LA FORMULE DE GAUSS RETENUE ( MINT = 2,3,4,5 )
C      ++++++++++++++++++++++++++++++++++++++++
         DO 151 I=1,2
            P(I) = P2(I)
  151    X(I) = X2(I)
      ELSE IF ( MINT .EQ. 3 ) THEN
         DO 152 I=1,3
            P(I) = P3(I)
  152    X(I) = X3(I)
      ELSE IF ( MINT .EQ. 4 ) THEN
         DO 153 I=1,4
            P(I) = P4(I)
  153    X(I) = X4(I)
      ELSE IF ( MINT .EQ. 5 ) THEN
         DO 154 I=1,5
            P(I) = P5(I)
  154    X(I) = X5(I)
      END IF
C      +++++++++++++++++++++++++++++++++++
C      ADRESSAGE DES STRUCTURES DE DONNEES
C      +++++++++++++++++++++++++++++++++++
      CALL SDREST(M,'MUA ',NFMUAM,NIMUAM,NZMUA,19,            NCMUA,
     +            ICMUA)
      NTDL = M(IAMUA2+10)
      IF ( NFMUAM .GT. 0 ) READ (NFMUAM) LE,(XM(IAMUA5+I-1),I=1,LE)
C
      IF((NIB.NE.NIU0).AND.(NIB.NE.NIBS).AND.(NIU0.NE.NIBS)) GOTO 22
         WRITE (IMPRIM,23)
         STOP
   22 CALL SDREST(M,'B   ',NFU0,NIU0,NZB,16,NCB0,ICB0)
      IAB40 = IAB4
      IF ( NFU0 .GT. 0 ) READ (NFU0) LE,(XM(IAB40+I-1),I=1,LE)
      IAFF  = 0
      LFF   = NDSM * NTDL
      CALL READRE(2,'  FF',IAFF,LFF,M,NSORT)
      CALL ATAR(NDSM,NTDL,M(IAB40),M(IAFF))
      IF ( MOPT .GE. 1 ) THEN
         IAB41 = 0
         CALL READRE(2,'TOTO',IAB41,LFF,M,NSORT)
         IF ( NFU0 .GT. 0 ) READ (NFU0) LE,(XM(IAB41+I-1),I=1,LE)
         CALL ATAR(NDSM,NTDL,M(IAB41),M(IAB40))
         CALL TUER('TOTO',M)
      END IF
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB2,ICB2)
      IAB42 = IAB4
      IF ( NFB .GT. 0 ) READ (NFB) LE,(XM(IAB42+I-1),I=1,LE)
      CALL COPISD(M,'B   ',5,NIB,NCB2,ICB2,NIBS,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      M(M(ICBS+2)+29) = NIBS
      M(M(ICBS+8)+2)  = 1
      IF ( IOPT .LE. 0 ) THEN
         M(M(ICBS+8)+7) = NDSM
      ELSE
         M(M(ICBS+8)+7) = NPAS * NDSM
      END IF
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,NMOB)
      CALL SDREST(M,'VVPR',NFVVPR,NIVVPR,NZVVPR,16,
     +            NCVVPR,ICVVPR)
      CALL LSVVPR(M,NFVVPR,ICVVPR)
      NVALPR = M(IAVVP2+1)
C     ON MET VVP3 ET VVP4 EN SIMPLE PRECISION
      iavvp2 = nzvvpr(9)
      ntvalp = m(iavvp2)
      ntvecp = m(iavvp2+2)
      print * , 'ntvalp , ntvecp = ', m(iavvp2) , m(iavvp2+2)
      if(ntvalp .ne. ntvecp) then
        write(imprim,*)' TYPE VALEURS  PROPRES = ', ntvalp     
        write(imprim,*)' TYPE VECTEURS PROPRES = ', ntvecp
        write(imprim,*)' BIZARRE TYPE DIFFERENTS '
      endif
      if(ntvalp .ne. 2) then
        iavvp3 = nzvvpr(12)
        lvvp3  = nzvvpr(13)
        iavvp4 = nzvvpr(15)
        lvvp4  = nzvvpr(16)
        call ctyvvp(M(iavvp3),M(iavvp3),lvvp3,M(iavvp4),M(iavvp4),lvvp4)
        nvalpr = m(iavvp2+1)
        lvvp3  = nvalpr 
        nzvvpr(13) = lvvp3
        M(ICVVPR+12) =  lvvp3
cc        CALL READRE(2,CHAR4(NVVP3),IAVVP3,LVVP3,M,NSORT)
        ncvepr = m(iavvp2+3) 
        lvvp4  = nvalpr * ncvepr
        nzvvpr(16) = lvvp4
        M(ICVVPR+15) =  lvvp4
cc        CALL READRE(2,CHAR4(NVVP4),IAVVP4,LVVP4,M,NSORT)
      endif
      if(mopt .eq. 2) then
        coef = XI(1)
        print *,'COEF = ', COEF,'LVVP3 = ',lvvp3

        do 999 iii = 1 , lvvp3
cc          xi(iii) = COEF * xm(iavvp3 + iii - 1)
          print *, 'TRANSI: Tous les XI(.) a ',COEF
          xi(iii) = COEF
 999    continue
        print *, 'XI = ', (XI(iii), iii= 1 , lvvp3)
      end if
C
C   ADRESSAGE DES TABLEAUX DE TRAVAIL F,SOS,T1,T2
C
      IAF   = 0
      IASOS = 0
      IAT1  = 0
      IAT2  = 0
      IF ( MINT .EQ. 0 ) THEN
         LF = NPAS + 1
      ELSE IF ( MINT .EQ. 1 ) THEN
         LF = 2 * NPAS + 1
      ELSE
         LF = MINT * NPAS
      END IF
      CALL READRE(2,'   F',IAF,LF,M,NSORT)
      IF ( IOPT .EQ. 0 ) THEN
         LSOS = NVALPR
      ELSE
         LSOS = NPAS * NVALPR
      END IF
      CALL READRE(2,' SOS',IASOS,LSOS,M,NSORT)
      CALL READRE(2,'  T1',IAT1,NTDL,M,NSORT)
      IF ( MOPT .GT. 0 ) THEN
         CALL READRE(2,'  T2',IAT2,NTDL,M,NSORT)
      END IF
C
C   INITIALISATION DU TABLEAU F (CAS OU INDF=0)
C
      IF ( INDF .EQ. 0 ) THEN
         IF ( MINT . EQ. 0 ) THEN
            DO 50 I=1,LF
               IF (FONINT) THEN
                  XM(IAF+I-1) = TEMP1(M, REAL(I-1) * DELTAT)
               ELSE
                  XM(IAF+I-1) = TEMPS(REAL(I-1) * DELTAT)
               END IF
   50       CONTINUE
         ELSE IF ( MINT .EQ. 1 ) THEN
            DO 51 I=1,LF
               IF (FONINT) THEN
                  XM(IAF+I-1) = TEMP1(M, REAL(I-1) * DELTAT / 2.)
               ELSE
                  XM(IAF+I-1) = TEMPS(REAL(I-1) * DELTAT / 2.)
               END IF
   51       CONTINUE
         ELSE
            DO 52 I=1,NPAS
               NA = IAF + MINT * ( I - 1 ) - 1
               DO 53 J=1,MINT
                  S = ( I - 1 + X(J) ) * DELTAT
                  IF (FONINT) THEN
                     XM(NA+J) = TEMP1(M,S)
                  ELSE
                     XM(NA+J) = TEMPS(S)
                  END IF
   53          CONTINUE
   52       CONTINUE
         END IF
         IF ( IMPRE .GE. 3 ) WRITE (IMPRIM,499) (XM(IAF+I-1),I=1,LF)
      END IF
C
C   AIGUILLAGE SUIVANT MOPT ,MINT ET INDF
C   -------------------------------------
      NBSM = LF * NDSM
      IF ( MINT .EQ. 0 ) THEN
         IF ( MOPT .EQ. 0 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE1(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,DELTAT,M(IASOS),M(IAT1),NFBS)
            ELSE
               CALL MODE11(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),NFBS)
            END IF
         ELSE IF ( MOPT .EQ. 1 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE4(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE44(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         ELSE
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE7(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),IOPT,NTDL,
     +           NVALPR,NPAS,NDSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE77(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),IOPT,NTDL,
     +      NVALPR,NPAS,NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         END IF
      ELSE IF ( MINT .EQ. 1 ) THEN
         IF ( MOPT .EQ. 0 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE2(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,NPAS,
     +              NDSM,DELTAT,M(IASOS),M(IAT1),NFBS)
            ELSE
               CALL MODE22(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,NPAS,
     +              NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),NFBS)
            END IF
         ELSE IF ( MOPT .EQ. 1 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE5(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE55(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),IOPT,NTDL,NVALPR,
     +              NPAS,NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         ELSE
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE8(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),IOPT,NTDL,
     +         NVALPR,NPAS,NDSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE88(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),IOPT,NTDL,
     +       NVALPR,NPAS,NDSM,NBSM,DELTAT,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         END IF
      ELSE
         IF ( MOPT .EQ. 0 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE3(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),MINT,IOPT,NTDL,NVALPR,NPAS,
     +              NDSM,DELTAT,P,X,M(IASOS),M(IAT1),NFBS)
            ELSE
               CALL MODE33(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAF),M(IAMUA4),MINT,IOPT,NTDL,NVALPR,NPAS,
     +              NDSM,NBSM,DELTAT,P,X,M(IASOS),M(IAT1),NFBS)
            END IF
         ELSE IF ( MOPT .EQ. 1 ) THEN
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE6(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),MINT,IOPT,NTDL,
     +       NVALPR,NPAS,NDSM,DELTAT,P,X,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE66(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),M(IAF),M(IAMUA4),MINT,IOPT,NTDL,
     +   NVALPR,NPAS,NDSM,NBSM,DELTAT,P,X,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         ELSE
            IF ( INDF .EQ. 0 ) THEN
               CALL MODE9(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +              M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),MINT,IOPT,
     +   NTDL,NVALPR,NPAS,NDSM,DELTAT,P,X,M(IASOS),M(IAT1),M(IAT2),NFBS)
            ELSE
               CALL MODE99(M(IAMUA5),M(IAB42),M(IAVVP3),M(IAVVP4),
     +             M(IAFF),M(IAB40),XI,M(IAF),M(IAMUA4),MINT,IOPT,NTDL,
     +   NVALPR,NPAS,NDSM,NBSM,DELTAT,P,X,M(IASOS),M(IAT1),M(IAT2),NFBS)
            END IF
         END IF
      END IF
      IF ( MOPT .GT. 1 )  CALL TUER('  T2',M)
      CALL TUER('   F',M)
      CALL TUER(' SOS',M)
      CALL TUER('  T1',M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,2000)
      CALL TUER('  FF',M)
      END
