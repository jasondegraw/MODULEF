       SUBROUTINE  CONDLU(M,SIGMA,NIVEAU,NFAMAT,NIAMAT,
     S                                   NFAMAC,NIAMAC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :    FACTORISATION DE GAUSS INCOMPLETE D'UNE MATRICE 
C   -----    STOCKEE SUIVANT LA S.D.E. AMAT PAR NIVEAU
C            (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   SIGMA  : REEL SIMPLE PRECISION PARAMETRE DE LA FACTORISATION
C   NIVEAU : NIVEAU DE LA FACTORISATION
C   NFAMAT : NO FICHIER DE LA S.D.E. AMAT (>=0)
C   NIAMAT : NO NIVEAU  DE LA S.D.E. AMAT
C
C   PARAMETRES DE SORTIE :
C   ----------------------
C   NFAMAC : NO FICHIER DE LA S.D.E. AMAC (>=0)
C   NIAMAC : NO NIVEAU  DE LA S.D.E. AMAC
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6     
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZAMAT(22)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(20),LO(9),IMPRE,IFILL(3)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,
     &                     NAMAT1,IAMAT1,LAMAT1,
     &                     NAMAT2,IAMAT2,LAMAT2,
     &                     NAMAT3,IAMAT3,LAMAT3,
     &                     NAMAT4,IAMAT4,LAMAT4,
     &                     NAMAT5,IAMAT5,LAMAT5,
     &                     NAMAT6,IAMAT6,LAMAT6
      EQUIVALENCE (NEAMAT,NZAMAT(1))
C
1000  FORMAT(1X,80('&')/,' MODULE CONDLU : ',20A4,/1X,80('&')/
     &' SIGMA  =    ',G13.6,'   NIVEAU =',I5/,
     &' NFAMAT =',I5,' NIAMAT =',I5,/,
     &' NFAMAC =',I5,' NIAMAC =',I5/)
2000  FORMAT(' ERREUR CONDLU : 1 DES S.D. A UN FICHIER < 0'/)
3000  FORMAT(' ERREUR CONDLU : LA STRUCTURE AMAT DE SUPPORT',I4,
     S' DE NIVEAU',I4,'  EST STOCKEE SUIVANT NCODSA =',I4)
C
      IF(IMPRE.NE.0) WRITE (IMPRIM,1000) (NX(I),I=1,20),
     S                     SIGMA,NIVEAU,NFAMAT,NIAMAT,
     S                                  NFAMAC,NIAMAC
C
      IF(NFAMAT.LT.0 .OR. NFAMAC.LT.0 ) THEN
      WRITE (IMPRIM,2000)
      STOP                                  
      END IF
C
C     MISE EN MC DE LA SDE AMAT
C     -------------------------
C
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,I,LE)       
      IF(NFAMAT.GT.0) READ(NFAMAT) LAMAT6,(M(IAMAT6-1+I),I=1,LAMAT6)
      NTYTA =M(IAMAT2+1)
      CALL TYPMOT(NTYTA,NBREMO)
      NCODSA = M(IAMAT2+5)
      IF(NCODSA.GT.0) THEN
      WRITE (IMPRIM,3000) NFAMAT,NIAMAT,NCODSA
      STOP
      END IF            
      NTDL  = M(IAMAT3+1)                 
      IMAT4=IAMAT4
      LMAT4=LAMAT4
      IMAT5=IAMAT5
      LMAT5=LAMAT5
      IMAT6=IAMAT6
      LMAT6=LAMAT6
C
C                                          ADRESSAGE DE LA S.D.S. AMAC 
C                                          ........................... 
C                                                         
      CALL COPISD(M,'AMAT',4,NIAMAT,NCAMAT,ICAMAT,NIAMAC,NCAMAC,ICAMAC)
C     SAUVEGARDE DU COMMON         
      CALL INICSD(M,'AMAT',NIAMAC,NZAMAT,22,NCAMAC,ICAMAC)
C                          
C     CALCUL DE LA PLACE MEMOIRE DISPONIBLE
      CALL MAXTAM(M,IAMAX,LMAX)
      MAMAT5 = LMAX / ( NBREMO+1 )
      MAMAT5 = MAMAT5 / 4
      PRINT 123,LMAX,MAMAT5
123   FORMAT(' LMAX , MAMAT5 ',2I8)
C                          
C     ADRESSAGE DU TABLEAU AMAT4                                       
C     --------------------------                                       
C                                  
      NAMAT4=INCANO('AMA4',NIAMAC,3)  
      IAMAT4  = 0      
      LAMAT4  = LMAT4
      CALL READRE(1,CHAR4(NAMAT4),IAMAT4,LAMAT4,M,I)                   
C                          
C     ADRESSAGE DU TABLEAU AMAT5                                       
C     --------------------------                                       
C
      NAMAT5=INCANO('AMA5',NIAMAC,3)  
      IAMAT5  = 0      
      LAMAT5  = MAMAT5
      CALL READRE(1,CHAR4(NAMAT5),IAMAT5,LAMAT5,M,I)                   
C                                                                      
C     ADRESSAGE DU TABLEAU AMAT6                                       
C     --------------------------                                       
C                                                                      
      NAMAT6=INCANO('AMA6',NIAMAC,3)  
      IAMAT6  = 0      
      LAMAT6  = MAMAT5 * NBREMO
      CALL READRE(NTYTA,CHAR4(NAMAT6),IAMAT6,LAMAT6,M,I)
C                          
C     ADRESSAGE DU TABLEAU AMAT7                                       
C     --------------------------                                       
C                                                                      
      NAMAT7=INCANO('AMA7',NIAMAC,3)  
      IAMAT7 = 0
      LAMAT7 = LAMAT4
      CALL READRE(1,CHAR4(NAMAT7),IAMAT7,LAMAT7,M,I)                   
C
C     ADRESSAGE DES TABLEAUX AUXILIAIRES                               
C     ----------------------------------                               
C
      LAUX   = LAMAT5*4
      IAUX   = 0
      CALL READRE(1,':AUX',IAUX,LAUX,M,I)                 
      IAUX1  = IAUX
      IAUX2  = IAUX1+LMAT5*2
C                                                                      
C     CALCUL DES POINTEURS DU PRECONDITIONNEMENT                       
C     ------------------------------------------               
C   
      CALL CALPNT(NTDL,NIVEAU,MAMAT5,NCODSA,
     S                 M(IMAT4),M(IMAT5),
     S                 M(IAMAT4),M(IAMAT5),M(IAUX1), 
     S                 M(IAMAT7),M(IAMAT6),M(IAUX2))                 
C
C     DESTRUCTION DES TABLEAUX AUXILIAIRES
C     ------------------------------------
C                   
      CALL TUER(':AUX',M)       
C                  
C     MISE A JOUR DES LONGUEURS DES TABLEAUX
C     --------------------------------------
C                      
      LAMAT5=M(IAMAT4+NTDL)
      CALL ADRESS(1,CHAR4(NAMAT5),IAMAT5,LAMAT5,M,I)
C
      LAMAT6=LAMAT5*NBREMO
      CALL ADRESS(NTYTA,CHAR4(NAMAT6),IAMAT6,LAMAT6,M,I)
C        
C     ADRESSAGE DES TABLEAUX AUXILIAIRES                               
C     ----------------------------------                               
C         
      LAUX1  = NTDL*NBREMO
      IAUX1  = 0
      CALL READRE(NTYTA,':AUX1',IAUX1,LAUX1,M,I)                 
      LAUX2  = NTDL
      IAUX2  = 0
      CALL READRE(1,':AUX2',IAUX2,LAUX2,M,I)                 

C                                                              
C     CALCUL DE LA MATRICE DE PRECONDITIONNEMENT                       
C     ------------------------------------------                       
C
      IF(NTYTA.EQ.2) THEN
      DEBUT = DINFO('CPU')
      CALL CDLU1R(NTDL,SIGMA,
     S                 M(IMAT4),M(IMAT5),M(IMAT6), 
     S                 M(IAMAT4),M(IAMAT5),M(IAMAT6), 
     S                 M(IAMAT7),M(IAUX1), M(IAUX2))
      FIN = DINFO('CPU')
                      ELSE 
      DEBUT = DINFO('CPU')
      CALL CDLU1D(NTDL,SIGMA,
     S                 M(IMAT4),M(IMAT5),M(IMAT6), 
     S                 M(IAMAT4),M(IAMAT5),M(IAMAT6), 
     S                 M(IAMAT7),M(IAUX1), M(IAUX2))  
      FIN = DINFO('CPU')
      END IF
      TEMPS=FIN-DEBUT
      WRITE (IMPRIM,1100) NTDL,NIVEAU,LMAT5,LMAT6,LAMAT5,LAMAT6
1100  FORMAT(' ** NOMBRE D''INCONNUES',T45,I15,'          **',/
     S       ' ** NIVEAU DE FACTORISATION',T45,I15,'          **',/,
     S       ' ** LONGUEUR DU TABLEAU AMAT5',T45,I15,'          **',/,
     S       ' ** LONGUEUR DU TABLEAU AMAT6',T45,I15,'          **',/,
     S       ' ** LONGUEUR DU TABLEAU AMAC5',T45,I15,'          **',/,
     S       ' ** LONGUEUR DU TABLEAU AMAC6',T45,I15,'          **')
      WRITE (IMPRIM,1234) TEMPS
1234  FORMAT(' ** TEMPS CALCUL FACTORISATION',T45,D15.6,' SECONDES **')
C                                                                      
C     DESTRUCTION DES TABLEAUX AUXILAIRES                              
C     -----------------------------------                              
C                               
      CALL TUER(CHAR4(NAMAT7),M)                                       
      CALL TUER(':AUX1',M)       
      CALL TUER(':AUX2',M)       
C                                                                      
C                                         SAUVEGARDE DE LA S.D.S. AMAT 
C                                         ............................ 
C                                                                      
      M(IAMAT0+30) = MAX0(3,M(IAMAT0+30)+1)
      M(IAMAT2+2)=LAMAT5
      M(IAMAT2+3)=LAMAT6
      IF(NFAMAC.NE.0) THEN                                             
      CALL SDSAUV(M,'AMAT',NFAMAC,NIAMAC,NZAMAT,22,NCAMAC,ICAMAC,I)
      WRITE (NFAMAC) LAMAT6,(M(IAMAT6-1+I),I=1,LAMAT6) 
      END IF                                                           
C                                                                   
      RETURN                                                           
      END                                                              
