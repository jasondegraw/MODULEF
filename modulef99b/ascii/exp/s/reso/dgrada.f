      SUBROUTINE  DGRADA(M,EPS,NOMTA0,NCLRL,
     S                   NFBDCL,NIBDCL,NFNDL1,NINDL1,
     S                   NFAMAT,NIAMAT,NFBE,NIBE,
     S                   NFAMAC,NIAMAC,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : RESOLUTION D'UN SYSTEME LINEAIRE AX=B AVEC A NON SYMETRIQUE
C   ----- STOCKEE SUIVANT LA S.D.E. AMAT
C         (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C         DOUBLE GRADIENT CONJUGUE ACCELERE AVEC PRECONDITIONNEMENT
C
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   EPS    : REEL SIMPLE PRECISION PARAMETRE D ARRET DES ITERATIONS
C   NOMTA0 : NOM 4 CARACTERES DU TABLEAU D INITIALISATION
C            TABLEAUX(NDSM,NTDL) REEL SIMPLE OU DOUBLE
C            PRECISION SELON LE TYPE DE AMAT6 ET B4
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C            CE PARAMETRE PERMET UN RETOUR AUX INCONNUES INITIALES S IL
C            EST STRICTEMENT POSITIF
C   NFAMAT : NO FICHIER DE LA S.D.E. AMAT (>=0)
C   NIAMAT : NO NIVEAU  DE LA S.D.E. AMAT
C   NFBE   : NO FICHIER DE LA S.D.E. B (>=0)
C   NIBE   : NO NIVEAU  DE LA S.D.E. B
C   NFBDCL : NO FICHIER DE LA S.D.E. BDCL  (>=0) UTILE SI NCLRL>0
C   NIBDCL : NO NIVEAU  DE LA S.D.E. BDCL          ''
C   NFNDL1 : NO FICHIER DE LA S.D.E. NDL1  (>=0) UTILE SI NCLRL>0
C   NINDL1 : NO NIVEAU  DE LA S.D.E. NDL1          ''
C   NFAMAC : NO FICHIER DE LA S.D.E. AMAC (>=0)
C   NIAMAC : NO NIVEAU  DE LA S.D.E. AMAC
C   NFBS   : NO FICHIER DE LA S.D.S. B (>=0)
C   NIBS   : NO NIVEAU  DE LA S.D.S. B
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6      
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 CHAR4,NOMTA0
      DIMENSION M(*),NZB(16),NZAMAT(22),NZAMAC(22),NZBDCL(22)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(20),LO(9),IMPRE,IFILL(3)
      COMMON/ALB/NEB,NB0,IAB0,LB0,
     &               NB1,IAB1,LB1,
     &               NB2,IAB2,LB2,
     &               NB3,IAB3,LB3,
     &               NB4,IAB4,LB4
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,
     &                     NAMAT1,IAMAT1,LAMAT1,
     &                     NAMAT2,IAMAT2,LAMAT2,
     &                     NAMAT3,IAMAT3,LAMAT3,
     &                     NAMAT4,IAMAT4,LAMAT4,
     &                     NAMAT5,IAMAT5,LAMAT5,
     &                     NAMAT6,IAMAT6,LAMAT6
      COMMON/ALAMAC/NEAMAC,NAMAC0,IAMAC0,LAMAC0,
     &                     NAMAC1,IAMAC1,LAMAC1,
     &                     NAMAC2,IAMAC2,LAMAC2,
     &                     NAMAC3,IAMAC3,LAMAC3,
     &                     NAMAC4,IAMAC4,LAMAC4,
     &                     NAMAC5,IAMAC5,LAMAC5,
     &                     NAMAC6,IAMAC6,LAMAC6
      EQUIVALENCE (NEB,NZB(1)),(NEAMAT,NZAMAT(1)),(NEAMAC,NZAMAC(1))
C
      IMPR1=IABS(IMPRE) 
      IF(IMPR1.NE.0) WRITE (IMPRIM,1000) (NX(I),I=1,20),
     &EPS,NOMTA0,NCLRL,
     &NFBDCL,NIBDCL,NFNDL1,NINDL1,NFAMAT,NIAMAT,NFBE,NIBE,
     &NFAMAC,NIAMAC,NFBS,NIBS
C
      IF(NFAMAT.LT.0 .OR. NFBE.LT.0 .OR. NFBS.LT.0) THEN
      WRITE (IMPRIM,2000)
      STOP                                              
      END IF
C
C     MISE EN MC DE LA SDE AMAT
C     -------------------------
C                                                                   
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,I,LE)
      IF(NFAMAT.GT.0) READ(NFAMAT) LAMAT6,(M(IAMAT6-1+I),I=1,LAMAT6)
      NCODSA=M(IAMAT2+5)
      IF(NCODSA.GT.0) THEN
      WRITE (IMPRIM,3000) NFAMAT,NIAMAT,NCODSA
      STOP
      END IF
      NTYTA =M(IAMAT2+1)
      CALL TYPMOT(NTYTA,NBREMO)
C
C     MISE EN MC DE LA SDE AMAC
C     -------------------------
C                                                                   
      CALL SDREST(M,'AMAT',NFAMAC,NIAMAC,NZAMAC,22,I,LE)
      IF(NFAMAC.GT.0)  READ(NFAMAC) LAMAC6,(M(IAMAC6-1+I),I=1,LAMAC6)
C                          
C     ADRESSAGE DU TABLEAU AMAC7                                       
C     --------------------------                                       
C                                                                      
      NAMAC7=INCANO('AMA7',NIAMAC,3)  
      IAMAC7 = 0
      LAMAC7 = LAMAC4 
      CALL READRE(1,CHAR4(NAMAC7),IAMAC7,LAMAC7,M,I)                   
C
C     MISE EN M.C. DE LA S.D.E. B
C     ---------------------------
C
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF(NFBE.GT.0) READ(NFBE) LB4,(M(IAB4-1+I),I=1,LB4)
      NTYB=M(IAB2  )
      NDSM=M(IAB2+2)
      CALL TYPMOT(NTYB,NBREMO)
C
C     MISE EN M.C. DE LA S.D.E. NDL1
C     ------------------------------

      NOE1 = M(IAB2 + 6) + 1
      ND   = M(IAB2 + 8)
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     MISE EN MC DE LA SDE BDCL
C     -------------------------
C
      IF(NCLRL .GT. 0)
     &CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,I,LE)
C
C     COHERENCE DES DONNEES
C     ---------------------
C
      IF(NTYB.NE.NTYTA) THEN
      WRITE (IMPRIM,4000) NTYTA,NTYB
      STOP              
      END IF
C
      IF(NIBE-NIBS) 2,3,2
C
C     SDE ET SDS B SONT DISTINCTES  COPIE DES 5 PREMIERS TABLEAUX
C
    2 CALL COPISD(M,'B   ',5,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
C     SAUVEGARDE DU COMMON DE LA SDS
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      GOTO 4
C
    3 M(IAB0+30)=M(IAB0+30)+1
      NCBS=NCBE
      ICBS=ICBE
C
    4 IF(NCODSA.EQ.0) GO TO 1
C
C     LA MATRICE N EST PAS DIAGONALE
C     ------------------------------
C
      IAR=0
      LE = NTDL*NBREMO
      LR = LE*8
      CALL READRE(NTYB,':R  ',IAR,LR,M,I)
      IAR1=IAR
      IAR2=IAR1+LE
      IAP1=IAR2+LE
      IAP2=IAP1+LE
      IAAP=IAP2+LE
      IATP=IAAP+LE
      IAZ=IATP+LE
      IAX=IAZ+LE
C
C     RECHERCHE DU TABLEAU NOMTA0 POUR L INITIALISATION DE L'ALGORITHME
C     -----------------------------------------------------------------
C
     
      IF( CHAR4(INCANO('B  4',NIBS,3)) .EQ.NOMTA0) THEN  
      INITB0 = 0     
      IATAB0 = 1
      IF(IMPRE.NE.0) WRITE (IMPRIM,6000)       
                            ELSE 
      CALL TROUVE(NTYB0,NOMTA0,IATAB0,LTAB0,I,M)
      IF(IATAB0.LE.0) THEN
      INITB0 = 0
      IATAB0 = 1                 
      IF(IMPRE.NE.0) WRITE (IMPRIM,6000)       
                      ELSE
      INITB0 = 1
      IF(NTYB0.NE.NTYB .OR. LTAB0.NE.LB4) THEN
      WRITE (IMPRIM,5000) NOMTA0,NTYB0,NTYB,LTAB0,LB4
      STOP              
      END IF                    
      END IF  
      END IF
C
C     APPEL DE L ALGORITHME
C     ---------------------
C                                                    
      CALL CAPLU2(NTDL,M(IAMAC4),M(IAMAC5),M(IAMAC7))
      IF(NTYB.EQ.2) THEN
      DEBUT = DINFO('CPU')
      CALL DGRA1R(NTDL,NDSM,EPS,INITB0,K,
     &M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IATAB0),M(IAB4),
     &M(IAMAC4),M(IAMAC5),M(IAMAC6),M(IAMAC7),
     &M(IAR1),M(IAR2),M(IAP1),M(IAP2),M(IAAP),M(IATP),
     &M(IAZ),M(IAX))
      FIN = DINFO('CPU')
                     ELSE  
      DEBUT = DINFO('CPU')
      CALL DGRA1D(NTDL,NDSM,EPS,INITB0,K,
     &M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IATAB0),M(IAB4),
     &M(IAMAC4),M(IAMAC5),M(IAMAC6),M(IAMAC7),
     &M(IAR1),M(IAR2),M(IAP1),M(IAP2),M(IAAP),M(IATP),
     &M(IAZ),M(IAX))
      FIN = DINFO('CPU')
      END IF
      TEMPS=FIN-DEBUT
      WRITE (IMPRIM,1234) TEMPS
      WRITE (IMPRIM,2345) K
C
C     RETOUR EVENTUEL AUX D.L. INITIAUX
C     ---------------------------------
C
      CALL TUER(':R  ',M)
      CALL TUER(CHAR4(NAMAC7),M)
      IF(NCLRL.GT.0) THEN
      IF(NTYB.EQ.2) THEN
      CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
                    ELSE
      CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
      END IF
      END IF
      GO TO 10
C
C     MATRICE DIAGONALE
C     -----------------
C
    1 IF(NTYB.EQ.2) THEN
      CALL AXEBDR(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
                    ELSE
      CALL AXEBDD(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
      END IF

C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
C          
10    IF(NFBS.GT.0) THEN
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      WRITE (NFBS) LB4,(M(IAB4-1+I),I=1,LB4)
      END IF
C                                                       
      IF(IMPR1.NE.0) WRITE (IMPRIM,7000)
C
C1000 FORMAT(1X,80('&')/' MODULE DGRADA : ',20A4/1X,80('&')/            #GB
C    &' EPS    =',G13.6,' NOMTA0 = ',A4,' NCLRL =',I5/,                 #GB
C    &' NFBDCL =',I5,' NIBDCL =',I5,' NFNDL1 =',I5,' NINDL1 =',I5/,     #GB
C    &' NFAMAT =',I5,' NIAMAT =',I5,' NFBE   =',I5,' NIBE   =',I5/,     #GB
C    &' NFAMAC =',I5,' NIAMAC =',I5,' NFBS   =',I5,' NIBS   =',I5/)     #GB
C2000 FORMAT(' ERROR DGRADA : ONE OF THE I.D.S. HAS A FILE <0')         #GB
C3000 FORMAT(' ERROR DGRADA : STRUCTURE AMAT WITH SUPPORT',I4,'         #GB
C    & OF LEVEL',I4,'  IS STORED ACCORDING TO NCODSA =',I4)             #GB
C4000 FORMAT(' ERROR DGRADA : TYPES OF AMAT6 AND B4NOT EQUAL=',2I5)     #GB
C5000 FORMAT(' ERROR DGRADA : TYPE OF ARRAY NOMTA0 ',A4,' = ',I5,       #GB
C    &' INSTEAD OF ',I5,' NO OF WORDS=',I10,' INSTEAD OF',I10)          #GB
C6000 FORMAT(' INITIALISATION TO ZERO')                                 #GB
C7000 FORMAT(' END OF MODULE DGRADA')                                   #GB
C1234 FORMAT(' ** SOLUTION EXECUTION TIME',T45,D15.6,' SECONDES **')    #GB
C2345 FORMAT(' ** NUMBER OF ITERATIONS',T45,I15,'          **')         #GB
C
 1000 FORMAT(1X,80('&')/' MODULE DGRADA : ',20A4/1X,80('&')/            #F
     &' EPS    =',G13.6,' NOMTA0 = ',A4,' NCLRL =',I5/,                 #F
     &' NFBDCL =',I5,' NIBDCL =',I5,' NFNDL1 =',I5,' NINDL1 =',I5/,     #F
     &' NFAMAT =',I5,' NIAMAT =',I5,' NFBE   =',I5,' NIBE   =',I5/,     #F
     &' NFAMAC =',I5,' NIAMAC =',I5,' NFBS   =',I5,' NIBS   =',I5/)     #F
 2000 FORMAT(' ERREUR DGRADA : UNE  DES S.D.E. A UN FICHIER <0')        #F
 3000 FORMAT(' ERREUR DGRADA : LA STRUCTURE AMAT DE SUPPORT',I4,'       #F
     &DE NIVEAU',I4,'  EST STOCKEE SUIVANT NCODSA =',I4)                #F
 4000 FORMAT(' ERREUR DGRADA : TYPE DE AMAT6 ET B4 NON EGAUX=',2I5)     #F
 5000 FORMAT(' ERREUR DGRADA : TYPE TABLEAU NOMTA0 ',A4,' = ',I5,       #F
     &' AU LIEU DE ',I5,' NBRE DE MOTS=',I10,' AU LIEU DE',I10)         #F
 6000 FORMAT(' INITIALISATION  A ZERO')                                 #F
 7000 FORMAT(' FIN DU MODULE DGRADA')                                   #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION',T45,D15.6,' SECONDES **')    #F
 2345 FORMAT(' ** NOMBRE D''ITERATIONS',T45,I15,'          **')         #F
C      RETURN
      END

