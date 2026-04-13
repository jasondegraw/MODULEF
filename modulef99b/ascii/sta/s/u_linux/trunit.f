      SUBROUTINE TRUNIT(UNIT) 
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  TROUVER UN NUMERO D'UNITE LIBRE, C'EST-A-DIRE CONNECTE A AUCUN
C  ---    FICHIER. CE SOUS-PROGRAMME PRECEDE SOUVENT LE S.P. OUVRIR
C                                          
C  PARAMETRES DE SORTIE :                
C     UNIT   : NUMERO D'UNITE DU FICHIER 
C                                 
C  VERSION : BULL/MULTICS 
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT - INRIA - MARS 86                          
C  .....................................................................
      INTEGER UNIT                          
      LOGICAL OP                           
C                                          
      DO 1 I=10,99                         
         INQUIRE(UNIT=I,OPENED=OP)         
         IF (OP) GOTO 1                    
C                                          
C ON VERIFIE QUE LE FICHIER N'EST PAS PRECONNECTE
C EVITER CALL OUVRIR(...), QUI PEUT IMPRIMER INUTILEMENT L'OUVERTURE
         OPEN (I,STATUS='SCRATCH',ERR=1) 
         CLOSE(I,STATUS='DELETE',ERR=1)  
         UNIT=I                          
         RETURN                          
1     CONTINUE                           
C                                        
C EVITER CALL ARRET(XX), QUI CREERAIT UN CIRCUIT AVEC LA BIBLI. UTIL
      WRITE (IINFO('I'), *)' %%  ERREUR TRUNIT : IL N''Y A PLUS '   
     &   ,'D''ETIQUETTE LIBRE',' ENTRE 10 ET 99'                    
      CALL TILT                                                     
      STOP ' SUBROUTINE TRUNIT '                                    
      END                                                           
