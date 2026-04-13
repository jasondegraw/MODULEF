      SUBROUTINE TABAR2 (SIMP,VOIS,NE,ARETES,NAR,MAXAR,CHAINE,MAXCHA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  RECHERCHE DES ARETES LIBRES
C  ---     
C  IN  :CHAINE :TABLEAU DES SOMMETS RELIES A UN SOMMET DONNE PAR UNE 
C  --           ARETE QUE L'ON A JUGE CORRECTE
C  OUT :  LES ARETES ET LEUR NOMBRE NAR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  ERIC BRIERE DE L'ISLE           INRIA 1993
C  .....................................................................
C  ATTENTION !!!! ON N'UTILISE PAS LES REFERENCES (POUR L'INSTANT) !!!!
C  .....................................................................
      INTEGER SIMP(3,*),VOIS(3,*),ARETES(2,MAXAR),PERMU(2,3)
      INTEGER CHAINE(MAXCHA,*)
      DATA PERMU / 2,3,  1,3,  1,2/                      
       
      NAR = 0
      DO 10 I=1,NE 
         IF (SIMP(1,I) .LE .0 ) GOTO 10
         DO 20 J=1,3   
            IV = VOIS(J,I)
CCC (LE MAILLAGE EST SUPPOSE DANS UNE BOITE)  IF (IV.EQ.0) GOTO 20
            IF (SIMP(1,IV) .LE. 0 ) GOTO 20
C ON REGARDE SI LE 2EME SOMMET EST CHAINE AU 1ER :
            IA = MIN(SIMP(PERMU(1,J),I),SIMP(PERMU(2,J),I))
            IB = MAX(SIMP(PERMU(1,J),I),SIMP(PERMU(2,J),I))
            DO 60 K=1,MAXCHA 
               IF (CHAINE(K,IA) .EQ. 0 ) THEN
                  GOTO 30
               ELSE IF (CHAINE(K,IA) .EQ. IB ) THEN
                  GOTO 20
               ENDIF
60          CONTINUE
30          NAR = NAR + 1 
            IF (NAR .GT. MAXAR) THEN
               PRINT*,' %5 WARNING TABAR2 :  OVERFLOW LOCAL !!!!!'
               NAR = MAXAR
               GOTO 40
            ENDIF
            ARETES(1,NAR) = IA
            ARETES(2,NAR) = IB
20       CONTINUE
10    CONTINUE             
C  TRI LEXICOGRAPHIQUE :
40    CALL HPLX2I(ARETES,NAR)
C  COMPRESSION DES ARETES :
      IL = 1
      DO 50 ID = 2 , NAR 
         IF ((ARETES(1,ID) .NE. ARETES(1,IL)).OR.
     +      (ARETES(2,ID)  .NE. ARETES(2,IL))) THEN
            IL=IL+1
            ARETES(1,IL) = ARETES(1,ID)                   
            ARETES(2,IL) = ARETES(2,ID) 
         ENDIF      
50    CONTINUE
      NAR = IL
      END
      
