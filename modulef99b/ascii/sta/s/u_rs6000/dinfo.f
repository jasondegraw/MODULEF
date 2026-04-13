      DOUBLE PRECISION FUNCTION DINFO(MOTCLE)
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      CHARACTER*(*) MOTCLE
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :                                                                 
C     RETOURNER UNE INFORMATION DE TYPE DOUBLE PRECISION                
C                                                                       
C PARAMETRE D'ENTREE :                                                  
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR           
C                                                                       
C VERSION : BULL/MULTICS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508  
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER IINFO                                                     
      EXTERNAL IINFO                                                    
      INTEGER  TP(2),TZP(2)                                             
      DOUBLE PRECISION TOLD,TNEW                                        
      DOUBLE PRECISION CPUOLD,CPUNEW
      INTEGER COUNT                                                     
      DOUBLE PRECISION PETIT,GRAND,PRECIS
      INTEGER NEXT1(0:1)
      SAVE TOLD,COUNT                                                   

      DATA PETIT  /2.225074D-308/                                       
      DATA GRAND  /1.797693D+308/
      DATA PRECIS /2.225074D-308/                                       
      DATA COUNT/0/                                                     
      DATA NEXT1/1,0/                                                   
C                                                                       
C PLUS PETIT REEL POSITIF                                               
      IF (MOTCLE .EQ. 'PETIT') THEN                                     
        DINFO = PETIT                                                   
                                                                        
C PLUS GRAND REEL 
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN                                
             DINFO = GRAND
C
C PRECISION = PLUS PETIT NOMBRE P TEL QUE 1+P > 1 EN DOUBLE PRECISION   
C SUR MULTICS, LA MANTISSE CONTIENT 63 BITS EN D.P., ET P = 2**-63      
      ELSE IF (MOTCLE .EQ. 'PRECISION') THEN                            
         DINFO = PRECIS                                                 
C                                                                       
C TEMPS HORLOGE A PARTIR D'UN INSTANT FIXE                              
      ELSE IF (MOTCLE .EQ. 'HORLOGE') THEN                              
         CALL DAY_TIME(TP,TZP)
         DINFO=TP(1)+1.D-6*TP(2)                                        
C                                                                       
C ACCROISSEMENT DU TEMPS HORLOGE                                        
C - AU PREMIER APPEL, RETOURNE LA MEME VALEUR QUE DINFO('HORLOGE')      
C - ENSUITE, RETOURNE LA DIFFERENCE ENTRE LA VALEUR COURANTE DE         
C   L'HORLOGE ET LA VALEUR QU'ELLE AVAIT A L'APPEL PRECEDENT            
C REMARQUE : POUR QUE LE RESULTAT AIT UN SENS, L'UTILISATEUR DOIT       
C BIEN LOCALISER TOUS LES APPELS A DINFO('DELTA HORLOGE')               
      ELSE IF (MOTCLE .EQ. 'DELTA HORLOGE') THEN
         CALL DAY_TIME(TP,TZP)
         TNEW=TP(1)+1.D-6*TP(2)                                         
         IF(MOD(COUNT,2).EQ.0)THEN                                      
           DINFO=TNEW                                                   
         ELSE
           DINFO=TNEW-TOLD                                              
         ENDIF                                                          
         COUNT=NEXT1(COUNT)                                             
         TOLD=TNEW                                                      
C                                                                       
C TEMPS CPU A PARTIR D'UN INSTANT FIXE                                  
      ELSE IF (MOTCLE .EQ. 'CPU') THEN                                 
         CALL GETCPUTIME(TP)                                     
         DINFO=TP(1)+1.D-6*TP(2)                                       
C                                                                      
C ACCROISSEMENT DU TEMPS CPU                                           
C - AU PREMIER APPEL, RETOURNE LA MEME VALEUR QUE DINFO('CPU')          
C - ENSUITE, RETOURNE LA DIFFERENCE ENTRE LA VALEUR COURANTE DU        
C   TEMPS CPU ET LA VALEUR QU'IL AVAIT A L'APPEL PRECEDENT             
C REMARQUE : POUR QUE LE RESULTAT AIT UN SENS, L'UTILISATEUR DOIT       
C BIEN LOCALISER TOUS LES APPELS A DINFO('DELTA CPU')                  
      ELSE IF (MOTCLE .EQ. 'DELTA CPU') THEN                           
         CALL GETCPUTIME(TP)                                     
         CPUNEW=TP(1)+1.D-6*TP(2)                                      
         IF(MOD(COUNT,2).EQ.0)THEN                                     
           DINFO=CPUNEW                                                
         ELSE                                                          
           DINFO=CPUNEW-CPUOLD                                         
         ENDIF                                                         
         COUNT=NEXT1(COUNT)                                            
         CPUOLD=CPUNEW                                                 
C                                                                      
C ERREUR                                                               
      ELSE                                                             
        WRITE (IINFO('I'),*) 'DINFO : MOT-CLE INCONNU : ', MOTCLE      
         DINFO = 0.       
      END IF                                                           
      END                                                              
