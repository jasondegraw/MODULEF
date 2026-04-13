      SUBROUTINE SELED3(SIMP,VOIS,NBDET,NDET,NBDEP,NDEP,
     &                  IPPLUS,IELP,IP,IER)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TROUVER DANS NDET UN ELEMENT CONTENANT LE POINT IPPLUS ET NE
C     ---   CONTENANT PAS LE POINT IP, PAS PARMI LES NBDEP DEPARTS.
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1993     (REMARQUE : DE SELEDE)
C     .................................................................. 
      INTEGER NBDET,NBDEP,IELP,IP,IER
      INTEGER SIMP(3,*),VOIS(3,*),NDET(*),NDEP(*) 
      INTEGER I,J,K,IPPLUS
C 
      IER = 8  
C     ---   TROUVER UN ELEMENT DE NDET CONTENANT IPPLUS MAIS PAS IP
      DO 4 I=1,NBDET 
         DO 5 J=1,3 
            IF ( IPPLUS .EQ. SIMP(J,NDET(I)) ) THEN 
               IELP = NDET(I)
               DO 6 K=1,NBDEP
                  IF ( IELP .EQ. NDEP(K) ) GO TO 4
    6          CONTINUE 
               IER = 0
               RETURN
            END IF
    5    CONTINUE
    4 CONTINUE 
C
      END
