import re,sys
src,dst=sys.argv[1],sys.argv[2]; out=[]; n=0
for line in open(src).read().splitlines():
    if line.startswith('@@SUB '): out+=['*'+line[6:]+'*','']; continue
    m=re.fullmatch(r'!\[(.*)\|[\d.]+\]\((.+)\)',line)
    if m:
        cap,path=m.groups()
        if not cap: out.append(f'![]({path})')
        else: n+=1; out+=[f'![Σχήμα {n}]({path})','',f'*Σχήμα {n}. {cap}*']
        continue
    out.append(line)
open(dst,'w').write('\n'.join(out)+'\n')
