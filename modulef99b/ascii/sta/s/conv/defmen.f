      SUBROUTINE DEFMEN(ICAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : AIDE POUR CNVDEF
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE INRIA 1985
C  ...................................................................
      COMMON /UNITES/LECTEU,IMPRIM,FILUNI(30)
C
      IF ( ICAS .EQ. 0 ) THEN
         WRITE (IMPRIM,100)
      ELSE IF ( ICAS .EQ. 1 ) THEN
         WRITE (IMPRIM,200)
      END IF
C
C 100 FORMAT(' ** EXAMPLE OF VARIATIONAL UNKNOWNS :'/                   #GB
C    +       '    - DISPLACEMENT IN X','    - DISPLACEMENT IN Y'/       #GB
C    +       '    - TEMPERATURE     ','     - PRESSURE'/                #GB
C    +       '    - TORSION COUPLE .....'/                              #GB
C    +       ' ** EXAMPLE OF DEGREES OF FREEDOM :'/                     #GB
C    +       '    - VALUE AT THE NODE','    - X DERIVATIVE'/            #GB
C    +       '    - NORMAL DERIVATIVE','    - SECOND DERIVATIVE ',      #GB
C    +       'IN X X .....'/                                            #GB
C    +       ' ** EACH TYPE OF NODE CORRESPONDS TO THE SAME ',          #GB
C    +       'DEFINITION'/                                              #GB
C    +       '    I.T.O THE VAR. UNK. AND TH D.O.F.'/)                  #GB
C 200 FORMAT(' ** NUMBER OF MNEMONICS OF D.O.F. :'/                     #GB
C    +       '    - 1 : VALUE AT THE NODE'/                             #GB
C    +       '    - 2 : X DERIVATIVE AT THIS NODE'/                     #GB
C    +       '    - 3 (4) : SAME IN Y (Z) '/                            #GB
C    +       '    - 5 (6) : TANGENTIAL (NORMAL) DERIVATIVE (T (N)) '/   #GB
C    +       '    - 7 : SECOND DERIVATIVE IN X XAT THIS NODE'/          #GB
C    +       '    - 8 (9 10 11 12) : SAME IN Y Y (Z Z  X Y  Y Z  Z X)'/ #GB
C    +       '    - 13 (14 15) : SAME T T (N N  T N)'/                  #GB
C    +       '    - 16 ..... : SEE SUBR. MNEMO(I) OR BROCHURE -2- ')    #GB
C
  100 FORMAT(' ** EXEMPLE D''INCONNUES VARIATIONNELLES :'/              #F
     +       '    - DEPLACEMENT EN X','    - DEPLACEMENT EN Y'/         #F
     +       '    - TEMPERATURE     ','    - PRESSION'/                 #F
     +       '    - COUPLE DE TORSION .....'/                           #F
     +       ' ** EXEMPLE DE DEGRES DE LIBERTES :'/                     #F
     +       '    - VALEUR AU NOEUD','     - DERIVEE EN X'/             #F
     +       '    - DERIVEE NORMALE','     - DERIVEE SECONDE EN X X',   #F
     +       '.....'/                                                   #F
     +       ' ** CHAQUE TYPE DE NOEUD CORRESPOND A LA MEME DEFINITION'/#F
     +       '    EN TERMES D''INC. VAR. ET DE D.L.'/)                  #F
  200 FORMAT(' ** NUMERO DES MNEMONIQUES DES D.L. :'/                   #F
     +       '    - 1 : VALEUR AU NOEUD'/                               #F
     +       '    - 2 : DERIVEE EN X EN CE NOEUD'/                      #F
     +       '    - 3 (4) : IDEM EN Y (Z) '/                            #F
     +       '    - 5 (6) : DERIVEE TANGENTE (NORMALE) (T (N)) '/       #F
     +       '    - 7 : DERIVEE SECONDE EN X X EN CE NOEUD'/            #F
     +       '    - 8 (9 10 11 12) : IDEM EN Y Y (Z Z  X Y  Y Z  Z X)'/ #F
     +       '    - 13 (14 15) : IDEM T T (N N  T N)'/                  #F
     +       '    - 16 ..... : VOIR SP MNEMO(I) OU BROCHURE -2- ')      #F
C
      END
