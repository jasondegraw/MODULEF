      SUBROUTINE CONOP5(NOP5,LNOP5,
     +                  NE,NUSOM,NREFS,NREFA,NREFF,LONG,NDSR,NDSD,
     +                  NEPO,NSEG,NTRI,NQUA,NTET,NPENT,NHEX,NSUP,NEF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CONOP5 ( CONOPO )
C                     -----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CONSTRUIRE NOP5
C  ---
C  IN   :
C  --
C  NE          : NOMBRE D' ELEMENT
C  NUSOM(.)    : NCGE,NDSDE,NUMERO DES POINTS
C  NREFS(.)    : REFERENCE DES SOMMETS
C  NREFA(.)    : REFERENCE DES ARETES
C  NREFF(.)    : REFERENCE DES FACES
C  OUT  :
C  ---
C  NOP5(.)     : REMPLI
C  LONG        : LONGUEUR DE NOP5
C  NDSR,NDSD   : NOMBRE DE REFERENCE ET DE SOUS DOMAINE
C  NEPO...NHEX : NOMBRE DE POINTS...HEXAEDRES
C  NEF         : NOMBRE D' ELEMENT FRONTALIER
C  ...................................................................
      DIMENSION NOP5(LNOP5),NUSOM(*),NREFS(*),NREFA(*),NREFF(*)
C     
      IMPRIM = IINFO('IMPRIMANTE') 
      ILANG  = IINFO('LANGUE')
      IA = 1
      I1 = 1
      I2 = 1
      I3 = 1
      I4 = 1
      DO 13 J=1,NE 
         IF ( IA +  100 .GT. LNOP5 ) THEN   
           IF ( ILANG .EQ. 0 ) THEN
           WRITE(IMPRIM,*)' %%  ERREUR CONOP5 : TAILLE INSUFFISANTE' 
           WRITE(IMPRIM,*)' ON EN EST A L''ELEMENT ',J-1,' SUR ',NE
           ELSE
           WRITE(IMPRIM,*)' %%  ERROR CONOP5 : NOT ENOUGH MEMORY' 
           WRITE(IMPRIM,*)' WE ARE AT ELEMENT ',J-1,' INSTEAD OF ',NE
           END IF
           CALL TILT 
         END IF
         NCGE  = NUSOM( I1 )
         NDSDE = NUSOM( I1 + 1 )
         NDSD  = MAX0(NDSD,NDSDE)
         NPO   = NBSOME(NCGE)
         NBAR  = NBARET(NCGE)
         NBFA  = NBFACE(NCGE)
         NOP5( IA )     = NCGE
         NOP5( IA + 2 ) = NDSDE
         NOP5( IA + 3 ) = NPO
         CALL TRTATA( NUSOM(I1+2) , NOP5(IA+4) , NPO )
         INING = 10
         IAR   =  IA + NPO + 5
         IAROLD = IAR
         IF ( NBFA .LT. 4 ) GO TO 3
C     REFERENCES DES FACES
         DO 1 K=1,NBFA
            IF ( NREFF( I4 + K - 1 ) .NE. 0 ) GO TO 2
    1    CONTINUE
         GO TO 3
    2    CONTINUE
         INING = 1
         CALL TRTATA( NREFF(I4) , NOP5(IAR) , NBFA )
         DO 20 K=1,NBFA
            NDSR = MAX0(NDSR,NOP5(IAR+K-1))
   20    CONTINUE
         IAR   = IAR + NBFA
         GO TO 6
    3    CONTINUE
         IF ( NBAR .LT. 3 ) GO TO 7
C     REFERENCES DES ARETES
         DO 4 K=1,NBAR
            IF ( NREFA( I3 + K - 1 ) .NE. 0 ) GO TO 5
    4    CONTINUE
         GO TO 7
    5    CONTINUE
         INING = 2
    6    CONTINUE
         CALL TRTATA( NREFA(I3) , NOP5(IAR) , NBAR )
         DO 60 K=1,NBAR
            NDSR = MAX0(NDSR,NOP5(IAR+K-1))
   60    CONTINUE
         IAR   = IAR + NBAR
         GO TO 10
    7    CONTINUE
C     REFERENCES DES SOMMETS
         DO 8 K=1,NPO
            IF ( NREFS( I2 + K - 1 ) .NE. 0 ) GO TO 9
    8    CONTINUE
         GO TO 11
    9    CONTINUE
         INING = 3
   10    CONTINUE
         CALL TRTATA( NREFS(I2) , NOP5(IAR) , NPO )
         DO 100 K=1,NPO
            NDSR = MAX0(NDSR,NOP5(IAR+K-1))
  100    CONTINUE
         IAR   = IAR + NPO
   11    CONTINUE
         IF ( INING .EQ. 10 ) INING = 0
         NMAE = IAR - IAROLD + 1
         IF ( NMAE .EQ. 1 ) NMAE = 0
         NOP5( IA + 1 ) = NMAE
         IF ( NMAE .EQ. 0 ) GO TO 12
         NEF = NEF + 1
         NOP5( IA + NPO + 4 ) = INING
         IAR = IAR + 1
   12    CONTINUE
         IAR = IAR - 1
         I1 = I1 + NPO + 2
         I2 = I2 + NPO
         I3 = I3 + NBAR
         I4 = I4 + NBFA
         IA = IAR
         NCGE1 = MIN(NCGE,8)
         GO TO (121,122,123,124,125,126,127,128),NCGE1
  121    NEPO = NEPO + 1
         GO TO 13
  122    NSEG = NSEG + 1
         GO TO 13
  123    NTRI = NTRI + 1
         GO TO 13
  124    NQUA = NQUA + 1
         GO TO 13
  125    NTET = NTET + 1
         GO TO 13
  126    NPENT = NPENT + 1
         GO TO 13
  127    NHEX = NHEX + 1
         GO TO 13
  128    NSUP = NSUP + 1
   13 CONTINUE
      LONG = IAR - 1
      END
