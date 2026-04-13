      SUBROUTINE IMPSIG (LINDIC,INDIC,SIGMA,NOP,NELR,NPARAM,
     .                   NNCV,TRIGOG,NBNZA)
C
C***********************************************************************
C     BUT : IMPRESSION DES CONTRAINTES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1991                    :
C-----------------------------------------------------------------------
C
      LOGICAL          AXISYM,CDUNIL,IMPAIR
      INTEGER          DEB,FIN,INDIC(*),NBNZA(2,*),NELR(7,NEF),
     .                 NNCV(2,*),NOP(3,NE),NPARAM(3,NE),ZONE
      REAL             NBRE,SIGMA(4,NE)
      DOUBLE PRECISION TRIGOG(4,*)
      COMMON /CTFPAR/  CTFPA1(2),NE,CTFPA2(2),NBZC,CTFPA3,NBNC,CTFPA4,
     .                 NEF,CTFPA5(5)
      COMMON /CTFLOG/  CTFLO1,AXISYM,CTFLO2,CDUNIL,CTFLO3(11)
C
 1000 FORMAT (5X,2(I10,4E12.4))
 1001 FORMAT (I15,4E15.5)
C
      IMPRE  = IINFO ('BAVARD')
      IW     = IINFO ('I')
C
C - - CHOIX DES ELEMENTS
C
      IF (LINDIC.EQ.-1)
     .                 CALL TRIELE (LINDIC,INDIC,NELR,NPARAM,NNCV,NBNZA)
C
C - - CAS OU ON NE TRAITE QU'UN SEUL ELEMENT
C
      IF (LINDIC.EQ.1)  THEN
         IF (.NOT.AXISYM)  THEN
            WRITE (IW,'(///8X,72(1H+)/8X,''* CONTRAINTES''//8X,''ELEMENT
     .    SIGMA 11    SIGMA 22    SIGMA 12    SIGMA 33''/)')
         ELSE
            WRITE (IW,'(///8X,72(1H+)/8X,''* CONTRAINTES''//8X,''ELEMENT
     .    SIGMA RR    SIGMA ZZ    SIGMA RZ    SIGMA TA''/)')
         END IF
         NEL = INDIC(1)
         WRITE (IW,1000)  NEL,(SIGMA(I,NEL),I=1,4)
C
C - - CAS OU L'ON TRAITE PLUSIEURS ELEMENTS
C
      ELSE IF (LINDIC.GT.1)  THEN
         IF (.NOT.AXISYM)  THEN
            WRITE (IW,'(///8X,72(1H+)/8X,''* CONTRAINTES''//8X,''ELEMENT
     .    SIGMA 11    SIGMA 22    SIGMA 12    SIGMA 33   ELEMENT    SIGM
     .A 11    SIGMA 22    SIGMA 12    SIGMA 33''/)')
         ELSE
            WRITE (IW,'(///8X,72(1H+)/8X,''* CONTRAINTES''//8X,''ELEMENT
     .    SIGMA RR    SIGMA ZZ    SIGMA RZ    SIGMA TA   ELEMENT    SIGM
     .A RR    SIGMA ZZ    SIGMA RZ    SIGMA TA''/)')
         END IF
C
         IMPAIR = .FALSE.
         IF ((LINDIC/2)*2 .NE. LINDIC)  IMPAIR = .TRUE.
C
         DO 1 I=1,LINDIC-1,2
         NEL1 = INDIC(I  )
         NEL2 = INDIC(I+1)
         WRITE (IW,1000)  NEL1,(SIGMA(K,NEL1),K=1,4),
     .                    NEL2,(SIGMA(K,NEL2),K=1,4)
    1    CONTINUE
         IF (IMPAIR)  THEN
            NEL = INDIC(LINDIC)
            WRITE (IW,1000)  NEL,(SIGMA(I,NEL),I=1,4)
         END IF
      END IF
C
C - - IMPRESSION COMPLEMENTAIRE DES CONTRAINTES NORMALES,
C - - DE CISAILLEMENT ET TANGENTIELLES POUR LES NOEUDS DE CONTACT
C
      IF (CDUNIL .AND. IMPRE.GE.10)  THEN
         WRITE (IW,'(///,8X,72(1H+)/8X,''* CONTRAINTES (N,T) POUR LES NO
     .EUDS DE CONTACT'')')
*
         FIN = 0
         DO 4 ZONE=1,NBZC
         NBNDZ  = NBNZA(1,ZONE)
         DEB    = FIN+1
         FIN    = FIN+NBNDZ
         NREFER = IABS (NNCV(2,DEB))
         ANGLE  = SNGL (TRIGOG(1,ZONE))
         S      = SNGL (TRIGOG(2,ZONE))
         C      = SNGL (TRIGOG(3,ZONE))
*
         WRITE (IW,'(//10X,''ZONE '',I3,''  REFERENCE '',I3,''  ANGLE (O
     .X,N)'',E12.3/10X,''NO    CONTRAINTES '',32(1H-),9X,''MODULE''/10X,
     .''NOEUD        NORMALE   CISAILLEMENT   TANGENTIELLE'')')
     .              ZONE,NREFER,ANGLE
*
         DO 4 I=DEB,FIN
         ND = NNCV(1,I)
*
         NBRE  = 0.
         VALM1 = 0.
         VALM2 = 0.
         VALM3 = 0.
         DO 3 NUMEL=1,NE
         DO 2 J=1,3
         IF (NOP(J,NUMEL).EQ.ND)  THEN
            NBRE  = NBRE+1.
            VALM1 = VALM1 + SIGMA(1,NUMEL)
            VALM2 = VALM2 + SIGMA(2,NUMEL)
            VALM3 = VALM3 + SIGMA(3,NUMEL)
            GOTO 3
         END IF
    2    CONTINUE
    3    CONTINUE
         VALM1 = C*VALM1/NBRE
         VALM2 = S*VALM2/NBRE
         VALM3 =   VALM3/NBRE
*
         SGN   = VALM1*C + (VALM2 + 2.*VALM3*C)*S
         SGTX  = VALM1 + VALM3*S - SGN*C
         SGTY  = VALM2 + VALM3*C - SGN*S
         FTMOD = SQRT (SGTX*SGTX + SGTY*SGTY)
*
         WRITE (IW,1001)  ND,SGN,SGTX,SGTY,FTMOD
    4    CONTINUE
      END IF
C
      END
