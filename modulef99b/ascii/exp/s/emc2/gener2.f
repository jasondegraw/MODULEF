        subroutine gener2(label)
      integer label
c
c     genere donnes sur l'etiquette label pour apnopo a partir de la bd
c
      include 'emc2_commons.ins'
      call gene12(label,
     +            work,
     +            work(2*mxbd+1),
     +            work(4*mxbd+1),
     +            work(5*mxbd+1),
     +            work(6*mxbd+1)   )
      end
