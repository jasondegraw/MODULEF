c     f_lisp
      function nrever(pt1)
      integer pt1
c
c     nrever= pointeur sur la liste pt1 inversee (sur place)
c     elle modifie  la liste pt1  et pt1
c                                    ===
c
      include 'cmmlistes.ins'
c
      integer preced,nrever
 
      preced=nil
1     continue
      if(pt1.ne.nil)then
        nrever=cdr(pt1)
        cdr(pt1)=preced
        preced=pt1
        pt1=nrever
        goto 1
      endif
      nrever=preced
      pt1   =preced
      end
