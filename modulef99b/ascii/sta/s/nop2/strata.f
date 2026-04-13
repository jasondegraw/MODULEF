        SUBROUTINE STRATA(COOR,POIDS,SIMP,VOIS,ARETES,NAR,
     &     NE,NP,NEMAX,NPMAX,SORTIE,
     +     ILIST,X0,Y0,X1,Y1,HMIN,TETE,HCON,IBLOC,JBLOC,LINK,
     +     ECHAN,HECHAN,MAXECHAN,CHAINE,MAXCHA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CREATION DES POINTS INTERNES DE L'ELEMENT  INI A L'ELEMENT NE
C  ---    
C  IN  :CHAINE :TABLEAU DES SOMMETS RELIES A UN A SOMMET DONNE PAR UNE 
C  --           ARETE QUE L'ON A JUGE COMME ETANT CORRECTE
C  OUT : SORTIE ET ILIST ( CF TETHB2  )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ERIC BRIERE DE L'ISLE & PL. G. INRIA 1993 
C  .....................................................................
      PARAMETER (MAXLISTE=3000)
      INTEGER IA,IB
      REAL COOR(2,NPMAX),POIDS(NPMAX)
      INTEGER SIMP(3,NEMAX),VOIS(3,NEMAX),CHAINE(MAXCHA,NPMAX)
C
      INTEGER ARETES(2,*)  ,LISTE(MAXLISTE),NBLISTE
      INTEGER TETE(0:IBLOC,0:JBLOC),LINK(NPMAX),PERMU(2,3) 
      REAL    HCON(0:IBLOC,0:JBLOC),X0,Y0,X1,Y1,DELTA
      REAL    ECHAN(2,MAXECHAN),HECHAN(MAXECHAN)
      CHARACTER*6 SORTIE
      DATA PERMU / 2,3,  1,3,  1,2/
  100 FORMAT(A)
C
C      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      SORTIE = 'RIEN  '
C     
      ILIST  = 0
      LIBRE  = NP + 1
      DELTA  = X1 - X0
      LONGUX = DELTA / IBLOC  
      DELTA  = Y1 - Y0  
      LONGUY = DELTA / JBLOC  
      DO 30 IAR=1,NAR        
         IA=ARETES(1,IAR)
         IB=ARETES(2,IAR)
         CALL DISCAR (X0,Y0,X1,Y1,HMIN,LONGUX,LONGUY,IA,IB,COOR,POIDS,
     +                HCON,IBLOC,JBLOC,ECHAN,HECHAN,MAXECHAN,NBECHAN) 
         NPNEW = NP
         CALL DECPAR (ECHAN,HECHAN,NBECHAN,COOR,POIDS,NPNEW,NPMAX)
         IF ( NPNEW .LE. NP ) THEN
            GO TO 30
         ELSE
            NP = NPNEW
         END IF
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  !! ATTENTION !! LES SOMMETS DOIVENT ETRE ORDONNE DANS COOR
C                  DE MANIERE A CE QUE LE 1ER SOIT LE PLUS PRES DU
C                  DEBUT DE L'ECHANTILLONAGE ET LES AUTRES DE MEME A
C                  LA SUITE.
C      EN EFFET, JE DOIT POUVOIR RETROUVER FACILEMENT LES NOUVELLES 
C      ARETES.        
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
         NBLISTE=1
         LISTE(NBLISTE)=IA
         DO 10 I = LIBRE,NP
            CALL MJSCON(COOR,POIDS,I,NPDATA,
     +                  TETE,IBLOC,JBLOC,LINK,SORTIE,LIBRE)
            IF ( SORTIE .EQ. 'INSERT' ) THEN  
               NBLISTE=NBLISTE+1 
               IF (NBLISTE.GT.MAXLISTE) THEN
                  WRITE (IMPRIM,100) ' %% STRATA : MANQUE DE PLACE (2)'
                  NBLISTE=MAXLISTE-1                     
                  GOTO 11
               ENDIF
               ILIST = ILIST + 1
               IF ( LIBRE .GE. NPMAX ) THEN
                  WRITE (IMPRIM,100) ' %% STRATA : PLUS DE PLACE (3)'
                  SORTIE = 'RIEN  '
                  GO TO 20
               END IF
               LISTE(NBLISTE)=LIBRE
               COOR(1,LIBRE) = COOR(1,I)
               COOR(2,LIBRE) = COOR(2,I)
               POIDS(LIBRE) = POIDS(I)
               LIBRE = LIBRE + 1
            END IF
10       CONTINUE                  
11       NBLISTE=NBLISTE+1
         LISTE(NBLISTE)=IB
         NP=LIBRE-1  
C ON MARQUE EN LES CHAINANT LES COUPLES DE SOMMETS DONT L'ARETE 
C A ETE COUPEE :
         DO 50 K=1,MAXCHA
            IF (CHAINE(K,LISTE(1)).EQ.0) GOTO 70
50       CONTINUE                               
70       CONTINUE
         IF (K+1.LE.MAXCHA) THEN
            CHAINE(K+1,LISTE(1))=0
            CHAINE(K,LISTE(1))=LISTE(2)
         ELSE IF (K.LE.MAXCHA) THEN
            CHAINE(K,LISTE(1))=LISTE(2)
         ENDIF

         DO 40 J=2,NBLISTE-1
            CHAINE(3,LISTE(J))=0
            CHAINE(2,LISTE(J))=LISTE(J-1)
            CHAINE(1,LISTE(J))=LISTE(J+1)  
40       CONTINUE
      
         DO 52 K=1,MAXCHA
             IF (CHAINE(K,LISTE(NBLISTE)).EQ.0) GOTO 72
52       CONTINUE                               
72       CONTINUE
         IF (K+1.LE.MAXCHA) THEN
            CHAINE(K+1,LISTE(NBLISTE))=0
            CHAINE(K,LISTE(NBLISTE))=LISTE(NBLISTE-1)
         ELSE IF (K.LE.MAXCHA) THEN
            CHAINE(K,LISTE(NBLISTE))=LISTE(NBLISTE-1)
         ENDIF

30    CONTINUE

      SORTIE = 'FIN   '
C
   20 CONTINUE
      END
