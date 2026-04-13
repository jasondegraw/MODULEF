      REAL FUNCTION RINFO(MOTCLE)    
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :                               
C     RETOURNER UNE INFORMATION DE TYPE REAL
C                             
C PARAMETRE D'ENTREE :    
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR 
C                                                    
C VERSION : IBM6000                                
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :                                              
C.......................................................................
      CHARACTER*(*) MOTCLE     
      REAL PETIT,GRAND,PRECIS   
C                                
      DATA PETIT  /1.175494E-38/
      DATA GRAND  /3.000000E+38/
      DATA PRECIS /1.175494E-38/ 
C                         
C PLUS PETIT REEL POSITIF 
      IF (MOTCLE .EQ. 'PETIT') THEN 
         RINFO = PETIT 
C                    
C PLUS GRAND REEL   
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN 
         RINFO = GRAND              
C                                  
C PRECISION = PLUS PETIT NOMBRE P TEL QUE 1+P > 1 EN SIMPLE PRECISION 
C SUR MULTICS, LA MANTISSE CONTIENT 27 BITS EN S.P., ET P = 2**-27
      ELSE IF (MOTCLE .EQ. 'PRECISION') THEN        
         RINFO = PRECIS    
C                   
C ERREUR          
      ELSE        
         WRITE (IINFO('I'),*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.        
      END IF      
      END     
