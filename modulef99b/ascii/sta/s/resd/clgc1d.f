      SUBROUTINE CLGC1D(M,MBCL2,MBCL3,BCL4,IABCL4,NFBDCL,VTG,NIVO,
     +                  NTDL,NCODSA,MAT4,MAT5,DMAT6,NDSM,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : BLOQUER LES D.L.DES CONDITIONS AUX LIMITES DU TYPE U(I)=ALPHA
C  --- D UNE MATRICE DU TYPE S.D. AMAT (SEULS LES NON ZERO SONT STOCKES)
C      EVENTUELLEMENT DE LA S.D. B ASSOCIEE
C      VERSION DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR CLGC1R  BIBLIOTHEQUE RESR
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS   DECEMBRE 1979
C  ...................................................................
      DOUBLE PRECISION V,BCL4,DMAT6,B
      DIMENSION M(*),MBCL2(*),MBCL3(*),BCL4(*),MAT4(*),MAT5(*),DMAT6(*)
     +         ,B(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    6 FORMAT(/' %% ERREUR CLGC1D : TYPE DE BLOCAGE ',I3,' AU LIEU DE 5')
C
      NTYB = MBCL2(1)
      IF ( NTYB .NE. 5 ) THEN
         WRITE (IMPRIM,6) NTYB
         STOP
      END IF
      NCART = MBCL2(2)
      NOPFI = MBCL2(4)
      IF ( NCART .LE. 0 ) RETURN
C
      IA = 1
      LL = 1
      DO 2 I = 1,NCART
         IF (NOPFI.EQ.1) READ (NFBDCL) LE,L3,(MBCL3(J),J=1,L3),
     +                                    L4,(M(IABCL4-1+J),J=1,L4)
         NTCART = MBCL3(IA)
         V = BCL4(LL)
         NOEUD1 = MBCL3(IA+1)
C        ---   AIGUILLAGE SUIVANT LE TYPE DE LA CARTE   ---
           GO TO (  7,  8,  9,  3),NTCART
C          ---   TYPE 1   ---
    7      NOEUD2=NOEUD1
           NOEUD3=1
           ND1=MBCL3(IA+2)
           ND2=ND1
           ND3=1
           L=3
           GO TO   1
C          ---   TYPE 2   ---
    8      NOEUD2=MBCL3(IA+2)
           NOEUD3=MBCL3(IA+3)
           ND1=MBCL3(IA+4)
           ND2=ND1
           ND3=1
           L=5
           GO TO   1
C          ---   TYPE 3   ---
    9      NOEUD2=NOEUD1
           NOEUD3=1
           ND1=MBCL3(IA+2)
           ND2=MBCL3(IA+3)
           ND3=MBCL3(IA+4)
           L=5
           GO TO   1
C          ---   TYPE 4   ---
    3      NOEUD2=MBCL3(IA+2)
           NOEUD3=MBCL3(IA+3)
           ND1=MBCL3(IA+4)
           ND2=MBCL3(IA+5)
           ND3=MBCL3(IA+6)
           L=7
C
    1      CALL BLGC1D(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +     NTDL,NCODSA,MAT4,MAT5,DMAT6,NDSM,B)
C
           IF (NOPFI.EQ.1) GOTO 2
           IA = IA+L
           LL = LL+1
    2 CONTINUE
      END
