      SUBROUTINE TRAMAR(M,NTY,IA,N1,N2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     SP TRAMAR
C                     ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----
C      TRANSPOSITION D UNE MATRICE D ADRESSE IA DANS M
C      A 2 INDICES VARIANT DE 1 A N1, 1 A N2 ET DE TYPE NTY
C      POUR UN MOT MEMOIRE PAR VARIABLE (NTY=1,2,3,4)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS MARS 1978
C ......................................................................
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    4 FORMAT('0',130('%')/' ERREUR TRAMAR:APPEL AVEC UN TABLEAU DE TYPE
     +',I3,' AU LIEU DE 1,2,3 OU 4'/131('%'))
C
      IF(NTY.GE.5) GOTO 1
      IA1=0
      CALL READRE(NTY,':TRA',IA1,N1*N2,M,J)
      IA1=IA1-N2
      IAA=IA-1
      IAA1=IA1
           DO 2 J=1,N2
                 DO 3 I=1,N1
                 IAA=IAA+1
                 IAA1=IAA1+N2
                 M(IAA1)=M(IAA)
    3            CONTINUE
           IAA1=IA1+J
    2      CONTINUE
           IA1=IA1+N2
      CALL TRTATA(M(IA1),M(IA),N1*N2)
      CALL TUER(':TRA',M)
      RETURN
C
    1 WRITE (IMPRIM,4) NTY
      END
