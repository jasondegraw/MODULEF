      INTEGER FUNCTION PEAUAS(TABAR,NA,CODEAR,NP2,NUM)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : .NE. 0  SI NUM EST UNE ARETE FRONTIERE  
C     ---       (CF. PEAUAR)
C     TABAR(1,I) = MIN DES 2 NUMEROS DE SOMMETS
C     TABAR(2,I) = CHAINAGE
C     CODEAR(S)  = ADRESSE D'ENTREE DANS TABAR DE L'ARETE S
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR :  P.L. GEORGE (E. SALTEL) INRIA 1993
C     ......................................................... 
      INTEGER NP2,NA
      INTEGER NUM(2),SOMME,IADR,NMIN 
      INTEGER TABAR(2,NA),CODEAR(NP2)
C      
      SOMME = NUM(1) + NUM(2)  
      IADR  = CODEAR(SOMME) 
      NMIN  = MIN(NUM(1),NUM(2))
    1 CONTINUE
      IF ( IADR .NE. 0 )THEN
        IF( NMIN .EQ. TABAR(1,IADR) ) THEN 
           PEAUAS = IADR
           RETURN
        END IF
        IADR = TABAR(2,IADR)
        GO TO 1 
      ENDIF
      PEAUAS = 0
      END
