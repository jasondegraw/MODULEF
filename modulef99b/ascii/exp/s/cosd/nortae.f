      SUBROUTINE NORTAE(M,XM,DM,NFTAE,NITAE,NFTAES,NITAES,INDICB,
     +                                   FONINT,SOLEX,DSOLEX,NSM,NC1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : IMPRIMER LA SOLUTION EXACTE, LA SOLUTION CALCULEE,
C    ---    LES DIFFERENCES ABSOLUES ET RELATIVES ENTRE ELLES,
C           LES ERREURS L1,L2 ET MAX  POUR UNE SOLUTION ISSUES DE TAES
C ..................................................................
C    PARAMETRES  :
C    ----------
C     M,XM,DM    : TABLEAU DE TRAVAIL
C     NF(NI)SD   : S.D. MAIL , COOR , B ( LA SOLUTION CALCULEE )
C     LA SOLUTION EXACTE EST CONNUE ET DONNEE PAR LA FONCTION:
C     SOLEX(J,X,Y,Z)  : J  NUMERO DU D.L.  X,Y,Z  COORDONNEES
C ..................................................................
C    PROGRAMMEUR : B. MULLER   ** INRIA **  1988
C    MODIFIE 1990
C  .................................................................
      DOUBLE PRECISION DM(*),DU,DUCAL,DIFF,DIFR,DIFRU
      DOUBLE PRECISION  DNOMA1,DNORL2,DNORL1,DNORM2
      DOUBLE PRECISION DSOLEX
      CHARACTER*80 KINFO,KTITRE
      DIMENSION M(*),XM(*),NZTAE(22),IN(2,6)
      LOGICAL FONINT
      EXTERNAL SOLEX,DSOLEX
  100 FORMAT(106('-'),/,'|ELEMENT','|  COMP. ','| X          ',
     +    '| Y           ','|  SOL EXACTE ','| SOL CALCULEE',
     +    '| DIFFERENCE  ','|DIFF RELATIVE','|  %     |',/,110('-'))
  101 FORMAT(106('-'),/,'|ELEMENT','| COMP.  ','| X          ',
     +    '| Y           ','| Z      ','|  SOL EXACTE','| SOL CALCULEE',
     +    '| DIFFERENCE  ','|DIFF RELATIVE','|  %     |',/,110('-'))
  102 FORMAT(1X,'%% ERREUR NORTAE: LA SD-TAE DOIT CONTENIR LES',/,
     +         '                   CONTRAINTES REELLES (STRESS)')
  103 FORMAT(1X,'%% ERREUR NORTAE: LA DIMENSION DE L''ESPACE DOIT',/,
     +          '                  ETRE EGALE A 2 OU 3',/)
  300 FORMAT('|',I6,' | ',I6,' | ',6(E10.4,' |  '),F5.0,' |')
  301 FORMAT('|',I6,' | ',I6,' | ',7(E10.4,' |  '),F5.0,' |')
  900 FORMAT(1X,78('&')/' MODULE  NORTAE : ',20A4)
  304 FORMAT(1X,'%%ERREUR NORTAE: LA TAE CONTIENT MOINS DE:',I2,
     +          '                 CAS DE CHARGES'/)
  305 FORMAT(1X,'%%ERREUR NORTAE: LES CONTRAINTES ONT :',I2,
     +          '                 COMPOSANTES'/)
  400 FORMAT(//1X,'COMP',4X,' ERREUR     ',2X,' ERREUR     ',2X,
     +            '  ERREUR     ',2X,' ERREUR     ELEMENT',
     +            /9X,' ABSOLUE L2 ',2X,' RELATIVE L2 ',1X,
     +           '  RELATIVE L1 ',2X,' MAXIMUM ')
  500 FORMAT(/I3,T9,1X,E12.5,2X,E12.5,2X,E12.5,2X,E12.5,I6)
C
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
      KTITRE = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,900) KTITRE
C    RESTAURATION DE TAE
C    -------------------
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
C
C ---- INDTAE: VAUT -1 POUR LES TAE DE CONTRAINTES ISSUES DE STRESS
C ---- !!! ATTENTION CE TEST EST VALABLE POUR LES TAE 
C ---- DE LA VERSION 89 SEULEMENT
C ---- METTRE A JOUR VOTRE TAE
C
      INDTAE  = M(NZTAE(3)+30)
      IF(INDTAE.NE.-1)THEN
         WRITE(IMPRIM,102)
         STOP
      ENDIF
      IATAE4  = NZTAE(15)
      IATAE2  = NZTAE( 9)
      IATAE6  = NZTAE(21)
      IATAE5  = NZTAE(18)
C
      NTYTAE  = M(IATAE4+1)
      NE      = M(IATAE2)
      KCONT = 0
C      DNORL2 = 0.D0    OPTIM
C      DNORL1 = 0.D0    OPTIM
C      DNORM2 = 0.D0    OPTIM
C      RNOMAX = -RINFO('GRAND')   OPTIM
      ICONT  = 0
      NSM = NSM - 1
C
C ON STOCKE L 'ERREUR DANS UNE S.D DE TYPE TAE
      IF (INDICB.EQ.1) THEN
       NBRE = 4
       CALL COPISD (M,'TAE ',NBRE,NITAE,NCTAE,ICTAE,NITAES,NCTAES,
     &               ICTAES)
C - SAUVEGARDE DES PREMIERS TABLEAUX DE LA S.D.S TAE     ----
C
      CALL SDSAUV(M,'TAE ',NFTAES,NITAES,NZTAE,22,NCTAES,ICTAES,
     +                        NMETAE)
      ENDIF
C
      NTY2   = IINFO('REEL2')
      CALL TYPMOT(NTY2,NBREMO)
      LNORM  = NBREMO*NC1
      CALL READRE(NTY2,'SOM2',IASOM2,LNORM,M,NSORTI)
      CALL READRE(NTY2,'NOL2',IANOL2,LNORM,M,NSORTI)
      CALL READRE(NTY2,'NOL1',IANOL1,LNORM,M,NSORTI)
      CALL READRE(NTY2,'NOMX',IANOMX,LNORM,M,NSORTI)
C
      DO 4 I =1,NC1
         DM((IASOM2-1)/NBREMO+ I) = 0.
         DM((IANOL2-1)/NBREMO+ I) = 0.
         DM((IANOL1-1)/NBREMO+ I) = 0.
         DM((IANOMX-1)/NBREMO+ I) = 0.
    4 CONTINUE
C -----------------------
C BOUCLE SUR LES ELEMENTS
C -----------------------
      DO 12 I=1,NE
C  ------                           LECTURE DE TAE6
      READ(NFTAE) LETAE5,(M(IATAE5+I1-1),I1=1,LETAE5)
      READ(NFTAE) LE,LE1,(M(IATAE6-2+I2),I2=2,LE)
C
C  ------           LECTURE DU TABLEAU DESCRIPTEUR DES DEUX SUIVANTS
C
      IASIT2 = IATAE6 + M(IATAE6 + 1)
      IASIT3 = IATAE6 + M(IATAE6 + 2)
      NC     = M(IATAE6 + 8)
      NP     = M(IATAE6 + 5)
      NDIM   = M(IATAE6 + 4)
      NDSM   = M(IATAE6 + 7)
      IF(NDSM.LT.NSM)THEN
         WRITE(IMPRIM,304)NSM
         STOP
      ENDIF
      IF (NC.NE.NC1) THEN
         WRITE(IMPRIM,305)NC
         STOP
      ENDIF
C
C
C  ------               COMPTEUR D'IMPRESSION DE LA BANIERE
C
      KCONT = MOD (KCONT,20)
      IF (KCONT .EQ.0) THEN
           IF (NDIM .EQ. 2) THEN
              WRITE(IMPRIM,100)
           ELSE
              WRITE(IMPRIM,101)
           ENDIF
      ENDIF
      KCONT = KCONT + 1
      IF (NTYTAE .EQ. 5)  IASIT3 = (IASIT3 + 1)/2
C
C BOUCLE SUR LES POINTS
C
         DO 13 K0 = 1 , NP
           KK = IASIT2 + NDIM*(K0-1)
           K4 = 0
           IF (NDIM .EQ. 3) THEN
               Z = XM(KK+2)
           ELSEIF(NDIM .EQ. 2) THEN
               Z = 0.
           ELSE
               WRITE(IMPRIM,103)
               STOP
           ENDIF
C
C BOUCLE SUR LES COMPOSANTES DU TENSEUR DES CONRAINTES
C
          DO 10 K1 = 1 , NC1
C
C BOUCLE SUR LES NDSM CAS DE CHARGES
C
C            ICONT = ICONT + 1   OPTIM
            K4    = K4 + 1
            K5    = NDSM*NC1*(K0-1)+NDSM*(K1-1)+NSM
            IF (NTYTAE .EQ. 2) THEN
C
C---SIMPLE PRECISION---
C
C CAS DES FONCTIONS INTERPRETEES
C
              IF(FONINT)THEN
                 U     = SOLEX1(M,K4,XM(KK),XM(KK+1),Z)
C
C CAS D'UNE SUBROUTINE SOLEX
C
              ELSE
                 U     = SOLEX(K4,XM(KK),XM(KK+1),Z)
              ENDIF
              UCAL     = XM(IASIT3+K5)
              DUCAL    = DBLE(UCAL)
              DU       = DBLE(U)
            ELSE
C---DOUBLE PRECISION---
C
C CAS DES FONCTIONS INTERPRETEES
C
              IF(FONINT)THEN
                 DU     = SOLEX1(M,K4,XM(KK),XM(KK+1),Z)
C
C CAS D'UNE SUBROUTINE DSOLEX
C
               ELSE
                 DU     = DSOLEX(K4,XM(KK),XM(KK+1),Z)
              ENDIF
              DUCAL   = DM(IASIT3+K5)
            ENDIF
C
            DIFF    = DU - DUCAL
            DM((IASOM2-1)/NBREMO+K1) = DM((IASOM2-1)/NBREMO+K1)+DU*DU
           DM((IANOL2-1)/NBREMO+K1) = DM((IANOL2-1)/NBREMO+K1)+DIFF*DIFF
            DIFRU  = 100.
            IF(ABS(DU) .LE. 1.E-7) GO TO 7
            DIFR   = DIFF / DU
            IF(INDICB.EQ.1)  DM(IASIT3+K5) = ABS(DIFR)
            IF (ABS(DU) .GT. 1.E-3)THEN
                 DM((IANOL1-1)/NBREMO + K1) = DM((IANOL1-1)/NBREMO + K1)
     +                                        + ABS(DIFF/DU)
            ENDIF
            IF ( ABS(DIFR) .LE. 1.E+03 ) GO TO 6
            GO TO 7
    6       DIFRU = DUCAL / DU * 100.
            DNOMA1 = MAX(DM((IANOMX-1)/NBREMO + K1) ,ABS(DIFF/DU))
            IF (DNOMA1 .GT. DM((IANOMX-1)/NBREMO + K1)) THEN
              DM((IANOMX-1)/NBREMO + K1)  = DNOMA1
              IN(1,K1) = I
              IN(2,K1) = K1
            ENDIF
    7       IF ( ABS(DU) .LE. 1.E-7 .AND. ABS(DUCAL).GT.1.E-2) THEN
              DM((IANOL1-1)/NBREMO + K1) = DM((IANOL1-1)/NBREMO + K1)
     +                                      + ABS(DIFF/DU)
              DIFRU=0.
              DIFR = RINFO('GRAND')
              IF(INDICB.EQ.1)  DM(IASIT3+K5) = ABS(DIFR)
              DM((IANOMX-1)/NBREMO + K1) = RINFO('I')
              IN(1,K1) = I
              IN(2,K1) = K1
            ELSE IF (ABS(DU) .LE. 1.E-7) THEN
              DIFR = 0.
              IF(INDICB.EQ.1)  DM(IASIT3+K5) =ABS(DIFR)
            ENDIF
            IF (NDIM .EQ. 2) THEN
               WRITE (IMPRIM,300) I,K1,XM(KK),XM(KK+1),
     +         DU,DUCAL,DIFF,DIFR,DIFRU
            ELSE
              WRITE (IMPRIM,301) I,K1,XM(KK),XM(KK+1),Z,
     +         DU,DUCAL,DIFF,DIFR,DIFRU
            ENDIF
   10      CONTINUE
           IF (INDICB.EQ.1) THEN
             M(IATAE6+8) = NC1
             WRITE(NFTAES) LETAE5,(M(IATAE5+I1-1),I1=1,LETAE5)
             WRITE(NFTAES) LE,LE1,(M(IATAE6 + I2-2),I2=2,LE)
           ENDIF
   13      CONTINUE
   12      CONTINUE
C
      WRITE (IMPRIM,400)
      DO 14 K1 = 1 ,NC1
       DNORM2 = DSQRT(DM((IANOL2-1)/NBREMO+K1))
       DNORL2 = DSQRT(DM((IANOL2-1)/NBREMO+K1)/DM((IASOM2-1)/NBREMO+K1))
       DNORL1 = DM((IANOL1-1)/NBREMO + K1) / FLOAT(NE)
      WRITE(IMPRIM,500) K1,DNORM2,DNORL2,DNORL1,
     &                  DM((IANOMX-1)/NBREMO + K1) ,IN(1,K1)
   14 CONTINUE
      CALL TUER('NOL2',M)
      CALL TUER('NOL1',M)
      CALL TUER('NOMX',M)
      CALL TUER('SOM2',M)
      CALL TUER('ERRE',M)
      END
