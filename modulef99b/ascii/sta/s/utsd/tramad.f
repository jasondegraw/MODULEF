      SUBROUTINE TRAMAD(M,DM,NTY,IA,N1,N2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :TRANSPOSITION D UNE MATRICE D ADRESSE IA DANS M
C ---- A 2 INDICES VARIANT DE 1 A N1, 1 A N2 ET DE TYPE NTY
C      POUR 2 MOTS MEMOIRE PAR VARIABLE (NTY=5,6)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS FEVRIER 1979
C ......................................................................
      DOUBLE PRECISION DM
      DIMENSION M(*),DM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    4 FORMAT('0',130('%')/' ERREUR TRAMAD:APPEL AVEC UN TABLEAU DE TYPE
     +',I3,' AU LIEU DE 5 OU 6'/131('%'))
C
      IF(NTY.GE.7 .OR. NTY.LE.4)  GOTO 1
      IB1=0
      CALL READRE(NTY,':TRA',IB1,N1*N2*2,M,J)
      IA1=(IB1+1)/2
      IA1=IA1-N2
      IAA=(IA-1)/2
      IAA1=IA1
           DO 2 J=1,N2
                 DO 3 I=1,N1
                 IAA=IAA+1
                 IAA1=IAA1+N2
                 DM(IAA1)=DM(IAA)
    3            CONTINUE
           IAA1=IA1+J
    2      CONTINUE
      CALL TRTATA(M(IB1),M(IA),N1*N2*2)
      CALL TUER(':TRA',M)
      RETURN
C
    1 WRITE (IMPRIM,4) NTY
      END
