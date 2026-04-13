      SUBROUTINE REC3T5(NOP51,LONG51,NP1,NE1RP,IREPP,NE1RA,IREPA1,
     +                  NE1RF,IREPF1,
     +                  NOP52,NE2,NP2,NE2RP,NE2RA,IREPA2,NE2RF,IREPF2,
     +                  NOP53,NBPOC,NTPOC,NTPOC1,NREFP1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLER LES TABLEAUX NOP5
C  ---
C  NE1RP (2) : NOMBRE D'ELEMENTS MODIFIABLES ( POINTS )
C  IREPP(1:NE1RP) : LEUR ADRESSE DANS NOP51
C  IREPP(NE1RP+1:NE1RP+NE2RP) : LEUR ADRESSE DANS NOP52
C  NE1RA (2) : NOMBRE D'ELEMENTS MODIFIABLES ( ARETES )
C  IREPA1(2,NE1RA) (2) : ADRESSE ET POSITION DE L'ARETE DANS NOP51 (2)
C  NE1RF (2) : NOMBRE D'ELEMENTS MODIFIABLES  ( FACES )
C  IREPA1(2,NE1RF) (2) : ADRESSE ET POSITION DE LA FACE DANS NOP51 (2)
C  CES INFORMATIONS PROVIENNENT DE REFCO3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE INRIA 1986
C  ...................................................................
      DIMENSION NOP51(*),NOP52(*),NOP53(*),NTPOC(*),NREFP1(*),
     +    IREPP(*),NOPO(20),NTPOC1(*),IREPA1(2,*),IREPA2(2,*),
     +    IREPF1(2,*),IREPF2(2,*)
      NCOPNP = 1
C     ---------------------------------------------------------------
C     ---              LE MAILLAGE 1                              ---
C     ---------------------------------------------------------------
C     ---   RECOPIE PURE ET SIMPLE   :
      DO 1 I=1,LONG51
         NOP53(I) = NOP51(I)
    1 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES POINTS
      DO 3 I=1,NE1RP
         IA = IREPP(I)
         CALL CLNOIA(NCOPNP,NOP53,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAS .NE. 0 ) THEN
            DO 2 J=1,NPO
               NOP53(IAS + J - 1 ) = NREFP1(NOPO(J))
    2       CONTINUE
         END IF
    3 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES ARETES
      DO 4 I=1,NE1RA
         IA = IREPA1(1,I)
         CALL CLNOIA(NCOPNP,NOP51,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAR .NE. 0 ) THEN
            JAR = IREPA1(2,I)
            NOP53(IAR + JAR - 1 ) = 0
         END IF
    4 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES FACES
      DO 5 I=1,NE1RF
         IA = IREPF1(1,I)
         CALL CLNOIA(NCOPNP,NOP51,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAF .NE. 0 ) THEN
            JAF = IREPF1(2,I)
            NOP53(IAF + JAF - 1 ) = 0
         END IF
    5 CONTINUE
C     ---------------------------------------------------------------
C     ---              LE MAILLAGE 2                              ---
C     ---------------------------------------------------------------
C     ----   DO 50 (51) ==> NTPOC(1:NP2) = NOUVEAU NUMERO DES POINTS :
      NBPOCT = NBPOC
      IF ( NBPOCT .NE. 0 ) THEN
         NBPOC  = 0
         DO 50 J=1,NP2
            IF ( NTPOC(J) .EQ. 0 ) THEN
               NTPOC(J) = NP1 + J - NBPOC
            ELSE
               NBPOC = NBPOC + 1
            END IF
   50    CONTINUE
      ELSE
         DO 51 J=1,NP2
            NTPOC(J) = NP1 + J
   51    CONTINUE
      END IF
C
      IA = 1
      IAS = LONG51 + 1
      DO 10 I=1,NE2
C           ---  LE DEBUT   ---
         DO 6 J=1,4
            NOP53(IAS+J-1) = NOP52(IA+J-1)
    6    CONTINUE
         NMAE = NOP53(IAS + 1 )
         NNO  = NOP53(IAS + 3 )
C        ---   LES NUMEROS DES POINTS   ---
         DO 7 J=1,NNO
            NUM2 = NOP52(IA+3+J)
            NOP53(IAS+3+J) = NTPOC(NUM2)
    7    CONTINUE
         IA = IA + 4 + NNO
         IAS = IAS + 4 + NNO
         IF ( NMAE .EQ. 0 ) GO TO 10
            DO 8 J=1,NMAE
               NOP53(IAS+J-1) = NOP52(IA+J-1)
    8       CONTINUE
         IAS = IAS + NMAE
         IA  = IA  + NMAE
   10 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES POINTS
      DO 12 I=1,NE2RP
         IA = IREPP(I+NE1RP)
         CALL CLNOIA(NCOPNP,NOP52,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAS .NE. 0 ) THEN
            DO 11 J=1,NPO
               IN1 = NTPOC(NOPO(J))
               IF ( IN1 .LE. NP1 ) THEN
                  NOP53(IAS + LONG51 + J - 1 ) = NREFP1(IN1)
               END IF
   11       CONTINUE
         END IF
   12 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES ARETES
      DO 13 I=1,NE2RA
         IA = IREPA2(1,I) + LONG51
         CALL CLNOIA(NCOPNP,NOP53,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAR .NE. 0 ) THEN
             JAR = IREPA2(2,I)
             NOP53(IAR + JAR - 1 ) = 0
         END IF
   13 CONTINUE
C     ---   MODIFICATIONS   : REFERENCES DES FACES
      DO 14 I=1,NE2RF
         IA = IREPF2(1,I) + LONG51
         CALL CLNOIA(NCOPNP,NOP53,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         IF ( IAF .NE. 0 ) THEN
             JAF = IREPF2(2,I)
             NOP53(IAF + JAF - 1 ) = 0
         END IF
   14 CONTINUE
      END
