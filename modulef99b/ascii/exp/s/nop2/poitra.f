      SUBROUTINE POITRA(NBDET,NDET,SIMP,TROUVE,POIN,LONG,POINFA,NBPOFA)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : DRESSER LA LISTE DES POINTS DES ELEMENTS SIMP
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1994  ( REMARQUE : DE POITEF )
C     ................................................................. 
      INTEGER NBDET,NBPOIN,LONG,NBPOFA
      INTEGER SIMP(3,*),POIN(LONG),POINFA(NBPOFA),NDET(NBDET)
      INTEGER I,J,K,IMK,IEL,IPO,IFA,TROUVE
C     ------   LE POINT VOYEUR DE LA FACE EXTERNE   ------
      NBPOIN = 0 
      DO 1 I=1,NBDET 
         IEL = NDET(I)
         DO 1 J=1,3
            NBPOIN = NBPOIN + 1
            POIN(NBPOIN) = SIMP(J,IEL) 
    1 CONTINUE  
         
C     ------   TRI   ------
      CALL TRIEN1(POIN,NBPOIN) 
C     ------   COMPRESSION   ------
      K = 0
      DO I=2,NBPOIN 
        IMK       = I - K
        POIN(IMK) = POIN(I)
        IF( POIN(IMK-1) .EQ. POIN(IMK) )THEN
          K = K + 1
        ENDIF
      ENDDO
      NBPOIN = NBPOIN - K 
C     ------   LES NBPOIN POINTS SONT DANS POINFA ?   ------   
      IPO    = 1
      IFA    = 1 
      TROUVE = 0
    3 CONTINUE 
      IF ( IFA .LE. NBPOFA  .OR. IPO .LE. NBPOIN ) THEN
         IF ( IFA .GT. NBPOFA ) THEN 
            TROUVE = POIN(IPO)
            RETURN
         ELSE IF ( IPO .GT. NBPOIN ) THEN 
            PRINT *,' %% POITRA : ERREUR 1 ',IPO,NBPOIN
            CALL TILT
         ELSE IF ( POINFA(IFA) .EQ. POIN(IPO) ) THEN
            IPO = IPO + 1
            IFA = IFA + 1 
         ELSE 
            TROUVE = POIN(IPO) 
            RETURN
         END IF
         GO TO 3 
      END IF 
C
      END              
