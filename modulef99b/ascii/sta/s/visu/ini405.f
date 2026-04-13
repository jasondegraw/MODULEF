      subroutine ini405
       include 'td2d.ins'
       include 'lgparam.ins'
       external pticod
       integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(cutbd(fmark).eq.coupe)then
        call bactiv(pticod(def_coupe),.true.)    ! appel au menu def_coupe
        call setitm(pticod(coupe),'COUPE')
      else
        call bactiv(pticod(def_coupe),.false.)
        call setitm(pticod(coupe),'PAS\\COUPE')
c       plan de coupe:
        planco(1,fmark)=pobs(1,fmark)-pvu(1,fmark)
        planco(2,fmark)=pobs(2,fmark)-pvu(2,fmark)
        planco(3,fmark)=pobs(3,fmark)-pvu(3,fmark)
        planco(4,fmark)=-1.e+10
      endif
      end
