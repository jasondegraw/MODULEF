      SUBROUTINE IMPDEP (IDNC,UXY)
C
C***********************************************************************
C     BUT : IMPRESSION DES DEPLACEMENTS SOLUTIONS DU PROBLEME.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNIL
      INTEGER          IDNC(2,*)
      DOUBLE PRECISION UXY(NTDL)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(5),NBNC,CTFPA2(7)
      COMMON /CTFLOG/  CTFLO1(3),CDUNIL,CTFLO2(11)
C
 1000 FORMAT (I15,2G14.5,I9,2G14.5)
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
C
C - - DEPLACEMENTS GLOBAUX SOLUTIONS DU PROBLEME
C
      WRITE (IW,'(///8X,72(1H+)/8X,''* DEPLACEMENTS NODAUX''//10X,''NOEU
     .D     U(X)          U(Y)         NOEUD     U(X)          U(Y)''/)'
     .)
      IF (IMPRE.LT.10)  THEN
         IF (CDUNIL)  THEN
            DO 1 I=1,NBNC-1,2
            ND1  = IDNC(1,I)
            IDL1 = 2*(ND1-1)
            ND2  = IDNC(1,I+1)
            IDL2 = 2*(ND2-1)
            WRITE (IW,1000)  ND1,UXY(IDL1+1),UXY(IDL1+2),
     .                       ND2,UXY(IDL2+1),UXY(IDL2+2)
    1       CONTINUE
            IF ((NBNC/2)*2.NE.NBNC)  THEN
               ND1  = IDNC(1,NBNC)
               IDL2 = 2*ND1
               WRITE (IW,1000)  ND1,UXY(IDL2-1),UXY(IDL2)
            END IF
            WRITE (IW,'(/30X,''CI-DESSUS, NOEUDS DE CONTACT SEULEMENT'')
     .')
         ELSE
            NTNOE = MIN0 (NOE,20)
            DO 2 ND1=1,NTNOE-1,2
            IDL1=2*(ND1-1)
            ND2=ND1+1
            IDL2=2*(ND2-1)
            WRITE (IW,1000)  ND1,UXY(IDL1+1),UXY(IDL1+2),
     .                       ND2,UXY(IDL2+1),UXY(IDL2+2)
    2       CONTINUE
            IF ((NTNOE/2)*2.NE.NTNOE)
     .                        WRITE (IW,1000)  NOE,UXY(NTDL-1),UXY(NTDL)
         END IF
      ELSE
         DO 3 ND1=1,NOE-1,2
         IDL1=2*(ND1-1)
         ND2=ND1+1
         IDL2=2*(ND2-1)
         WRITE (IW,1000)  ND1,UXY(IDL1+1),UXY(IDL1+2),
     .                    ND2,UXY(IDL2+1),UXY(IDL2+2)
    3    CONTINUE
         IF ((NOE/2)*2.NE.NOE)
     .                        WRITE (IW,1000)  NOE,UXY(NTDL-1),UXY(NTDL)
      END IF
      WRITE (IW,'(/10X,70(1H-))')
C
      END
