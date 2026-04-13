C/MEMBR ADD NAME=VEMAIL,SSI=0
      SUBROUTINE VEMAIL(COORE,NUME,LNUME,NPT,NP,NPEL,NELEM,NDIM,NBI,
     +                  COORS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REPLACER A LEUR EMPLACEMENT INITIAL TOUT POINT DU MAILLAGE 
C ---   DONT LE DEPLACEMENT PAR "REGBAR" A CONDUIT A LA FORMATION D'UN
C       QUADRANGLE NEGATIF OU CROISE, OU D'UN TRIANGLE NEGATIF, DANS 
C       LE CAS OU IL NE L'ETAIT PAS AVANT "REGBAR".     
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C IN :
C --
C NUME  : TABLEAU DES NUMEROS DES ELEMENTS RANGE DANS L'ORDRE SUIVANT :
C         NOMBRE D'ELEMENTS PUIS NUMEROS DES ELEMENTS. NE SERT PAS ICI
C LNUME : LONGUEUR DU TABLEAU NUME
C NPT   : TABLEAU DES POINTS :
C         SI I EST LE NUMERO D'UN POINT DU MAILLAGE, ON A
C         NPT(I) = ADRESSE DANS NUME DU NOMBRE D'ELEMENTS AUXQUELS
C                  APPARTIENT CE POINT SI CE N'EST PAS UN POINT DE LA
C                  FRONTIERE
C         NPT(I) = 0 SINON
C NP    : NOMBRE DE POINTS DU MAILLAGE
C NPEL  : TABLEAU DES ELEMENTS :
C         SI NO EST LE NUMERO D'UN ELEMENT, ON A
C         NPEL(1,NO) = NUMERO DU TYPE D'ELEMENT
C                      ( 3 : TRIANGLE   4 : QUADRANGLE )
C         NPEL(J+1,NO) = NUMERO DU J-IEME POINT DE NO POUR J=1,--,4
C             ( NPEL(5,NO) = 0 SI L'ELEMENT EST UN TRIANGLE )
C NELEM : NOMBRE D'ELEMENTS DU MAILLAGE
C NDIM  : DIMENSION DE L'ESPACE
C NBI   : NOMBRE D'ITERATIONS
C
C IN/OUT :
C ------
C COORE : COORDONNEES DES POINTS DU MAILLAGE AVANT "REGBAR"
C COORS : COORDONNEES DES POINTS DU MAILLAGE APRES "REGBAR"
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  JF. BOUGEL  - 1993
C ...................................................................
      DIMENSION COORE(NDIM,NP),NUME(LNUME),NPT(NP),NPEL(5,NELEM),
     +          COORS(NDIM,NP)
      INTEGER G(4)
      LOGICAL CROISE

 1000 FORMAT(' %% WARNING VEMAIL : CREATION D''ELEMENTS SUSPECTS')

      IMPRIM = IINFO('IMPRIMANTE')

      NBPAS = 0

 80   CONTINUE

      IF (NBPAS .GE. 10) THEN
         WRITE (IMPRIM,1000)
         RETURN
      ENDIF

      CROISE = .FALSE.

      NBPAS = NBPAS + 1

      DO 10 I = 1,NELEM
         IF (NPEL(1,I) .EQ. 3) THEN

            DO 20 J = 1,3
               G(J) = NPEL(J+1,I)
 20         CONTINUE
            CALL MESELE(COORS,G,1,QUAL1,SURFAC,IRET)
            IF (QUAL1 .LE. 0) THEN
               CALL MESELE(COORE,G,1,QUAL2,SURFAC,IRET)
               IF (QUAL2 .GT. 0) THEN
                  CROISE = .TRUE.
                  DO 30 J = 1,3
                     DO 40 K = 1,NDIM
                        COORS(K,NPEL(J+1,I)) = COORE(K,NPEL(J+1,I))
 40                  CONTINUE
 30               CONTINUE
               ENDIF
            ENDIF

         ELSE 
            IF (NPEL(1,I) .EQ. 4) THEN
               DO 50 J = 1,4
                  G(J) = NPEL(J+1,I)
 50            CONTINUE
               CALL MESELQ(COORS,G,1,QUAL,SURFAC,IRET1)
C               IF (IRET1 .NE. 0) THEN
               IF (IRET1 .EQ. 2 .OR. IRET1 .EQ. 3) THEN
                  CALL MESELQ(COORE,G,1,QUAL,SURFAC,IRET2)
                  IF (IRET2 .NE. 2 .AND. IRET2 .NE. 3) THEN
                     CROISE = .TRUE.
                     DO 60 J = 1,4
                        DO 70 K = 1,NDIM
                           COORS(K,NPEL(J+1,I)) = COORE(K,NPEL(J+1,I))
 70                     CONTINUE
 60                  CONTINUE
                  ENDIF
               ENDIF
            ENDIF
         ENDIF
 10   CONTINUE

      IF (CROISE) GOTO 80

      END

