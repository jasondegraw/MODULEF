      SUBROUTINE CALPLU(NTDL,NIVEAU,LONG,MAT4,MAT5,                    
     S                  MAC4,MAC5,AUX1,MAC7,AUX2,AUX3)            
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CALPLU                                       
C                    -----------                                       
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LES POINTEURS DE LA MATRICE DE                   
C ----  PRECONDITIONNEMENT ASSOCIEE A LA FACTORISATION DE              
C       GAUSS INCOMPLETE DE A SUIVANT LA NOTION DE NIVEAU              
C                                                                      
C   PARAMETRES D'ENTREE:                                               
C   -------------------                                                
C   NTDL      : LE RANG DU SYSTEME                                     
C   NIVEAU    : PARAMETRE DE FACTORISATION INCOMPLETE                  
C   LONG      : NOMBRE MAXIMUM DE COEFFICIENTS DE MAC6                 
C   MAT4,MAT5 : LES POINTEURS ASSOCIES                                 
C   AUX1,2,3  : TABLEAUX DE TRAVAIL                                    
C                                                                      
C   PARAMETRE DE SORTIE:                                               
C   -------------------                                                
C   MAC4,MAC5,MAC7 : LES POINTEURS ASSOCIES                            
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6     
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAT4(*),MAT5(*),AUX1(*),AUX2(*),AUX3(*)                
      DIMENSION MAC4(*),MAC5(*),MAC7(NTDL)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)                             
C                                                                      
C     INITIALISATION DES POINTEURS                                     
C     ----------------------------                           
C
      IMPR1=IABS(IMPRE) 
      DO 1 I=1,NTDL+1                                                  
      MAC4(I)=MAT4(I)                                                  
1     CONTINUE           
      DO 2 I=1,MAT4(NTDL+1)                                            
      MAC5(I)=MAT5(I)                                                  
2     CONTINUE                                                         
      CALL CAPLU2(NTDL,MAC4,MAC5,MAC7)                                 
C                                                                      
C     BOUCLE SUR LE NIVEAU                                             
C     --------------------                                             
C                                                                      
      DO 3 NIV=1,NIVEAU                                                 
      CALL CAPLU1(NTDL,MAC4,MAC5,MAC7,AUX1,AUX2,AUX3)
      CALL CAPLU2(NTDL,MAC4,MAC5,MAC7)                                 
      IF(MAC4(NTDL+1).GT.LONG) THEN                                    
      WRITE(IMPRIM,2000) MAC4(NTDL+1),LONG 
      STOP                                                 
      END IF                                                           
3     CONTINUE                                                         
C                                                                      
C     IMPRESSIONS                                                      
C     -----------                                                      
C                                                                      
      IF(IMPR1.GE.2) THEN
      WRITE(IMPRIM,1000) NTDL,MAT4(NTDL+1),NIVEAU,MAC4(NTDL+1)
      END IF                                                           
C                                                                      
C1000 FORMAT(' NUMBER OF UNKNOWNS',T41,I8,/,                            #GB
C    S       ' NUMBER OF NONZEROS  OF A ',T41,I8,/,                     #GB
C    S       ' INCOMPLETE FACTORISATION  AT LEVEL',T41,I8,/,            #GB
C    S       ' NUMBER OF  NONZEROS OF CA',T41,I8)                       #GB
C2000 FORMAT(' FULL FACTORISATION  AT LEVEL',T41,I8)                    #GB
C
 1000 FORMAT(' NOMBRE D''INCONNUES',T41,I8,/,                           #F
     S       ' NOMBRE DE COEFFICIENTS NON NULS DE A ',T41,I8,/,         #F
     S       ' FACTORISATION INCOMPLETE DE NIVEAU',T41,I8,/,            #F
     S       ' NOMBRE DE COEFFICIENTS NON NULS DE CA',T41,I8)           #F
 2000 FORMAT(' FACTORISATION COMPLETE AU NIVEAU',T41,I8)                #F
      END                                                              
