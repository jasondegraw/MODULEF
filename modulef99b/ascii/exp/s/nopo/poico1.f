      SUBROUTINE POICO1(M,NOP21,NOP22,COOR1,COOR2,EPS,NBPOC,NTPOC1,
     +                    NTPOC,NE1,NE2,RFP1,RFP2,NOP51,NOP52)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LES POINTS COMMUNS A 2 MAILLAGES DANS LE OU
C  ---   L'OPTION DE RECOLLEMENT EST EGALE A 1
C        ( POICON MODIFIE : CHOISIR EN FONCTION DU NUMERO DE REFERENCE
C          DANS UNE LISTE DE POINT LA PAIRE DE POINTS QUI A LE PLUS DE
C          CHANCHE DE POUVOIR COLLER )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986, MODIFIE EN  NOVEMBRE 1988
C  ...................................................................
      DIMENSION NOP21(*),NOP22(*),COOR1(*),COOR2(*),NTPOC(*),M(*),
     +          NTPOC1(*),NOP51(*),NOP52(*),NOPO(20)
      INTEGER RFP1(*),RFP2(*)
  100 FORMAT(/' NOMBRE DE SOMMETS CONFONDUS GEOMETRIQUEMENT : ',I6/)
  110 FORMAT(/' ** LEUR LISTE ( SP. POICO1 ) : ')
  120 FORMAT(4(' |',I6,'   , ',I6))
  130 FORMAT(/)
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      NDIM   = IEGAL('DIMENSION ESPACE',NOP21(1),NOP22(1))
      NTACOO = IEGAL('TYPE DES AXES DE COOR.',NOP21(27),NOP22(27))
      NP1 = NOP21(22)
      NP2 = NOP22(22)
      NBHCD = MAX(256,NP1)
      CALL READRE(1,':HCD',IAHCD,NBHCD,M,NRET)
      CALL AZEROI(NP1,1,1,RFP1)
      CALL AZEROI(NP2,1,1,RFP2)
C
C     ---   REFERENCE DES POINTS :
C
      IA       = 1
      NCOPNP   = 1
      DO 2 I=1,NE1
         CALL CLNOIA(NCOPNP,NOP51,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         DO 3 J=1,NPO
            IPOI = NOPO(J)
            IF ( IAS .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP51(IAS+J-1)
            END IF
            RFP1(IPOI) = NREFS
    3   CONTINUE
  2   CONTINUE
      IA       = 1
      DO 4 I=1,NE2
         CALL CLNOIA(NCOPNP,NOP52,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         DO 5 J=1,NPO
            IPOI = NOPO(J)
            IF ( IAS .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP52(IAS+J-1)
            END IF
            RFP2(IPOI) = NREFS
    5   CONTINUE
  4   CONTINUE
C
C     ---  POINTS A RECOLLER  ---
C
      CALL RCPOP1(NDIM,COOR1,NP1,COOR2,NP2,NTPOC1,NTPOC,EPS,M(IAHCD),
     +            NBHCD,NBPOC,RFP1,RFP2)
      CALL TUER(':HCD',M)
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,100) NBPOC
      IF ( NBPOC .EQ. 0 ) RETURN
      IF ( IMPRE .LT. 3 ) RETURN
         CALL READRE(1,':IMP',IAIMP,2*NBPOC,M,NRET)
         LONG = 0
         DO 1 J=1,NP2
            I1 = NTPOC(J)
            IF ( I1 .NE. 0 ) THEN
               LONG = LONG + 1
               M(IAIMP+2*(LONG-1)  ) = I1
               M(IAIMP+2*(LONG-1)+1) = J
            END IF
    1    CONTINUE
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120) (M(IAIMP+2*(J-1)),M(IAIMP+2*(J-1)+1),
     +                      J=1,LONG)
         WRITE (IMPRIM,130)
         CALL TUER(':IMP',M)
      END
