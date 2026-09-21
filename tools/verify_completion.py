#!/usr/bin/env python3
"""Verify local manuscript/site artifacts without running statistical analyses."""
from pathlib import Path
from html.parser import HTMLParser
from urllib.parse import urlsplit, unquote
import argparse, csv, itertools, json, math, re, subprocess, sys
ROOT = Path(__file__).resolve().parents[1]
FORBIDDEN = [r'overleaf\.com/project/', r'GLLVMs_for_studying_behavioural_syndromes\.zip', r'(?:href|src)=[\"\'][^\"\']*(?:/MS/|\.\./MS/)']
class Links(HTMLParser):
    def __init__(self):
        super().__init__(); self.links=[]; self.text=[]; self.ids=set(); self.hidden=0
    def handle_starttag(self, tag, attrs):
        a=dict(attrs)
        if tag in ('script','style'):self.hidden+=1
        if 'id' in a:self.ids.add(a['id'])
        for k in ('href','src'):
            if k in a:self.links.append(a[k])
    def handle_endtag(self,tag):
        if tag in ('script','style'):self.hidden=max(0,self.hidden-1)
    def handle_data(self,data):
        if not self.hidden:self.text.append(data)
def private_hits(text):
    return [pat for pat in FORBIDDEN if re.search(pat,text,re.I)]

def manuscript_software_scope(active):
    """Allow the single transparent package statement the author requested."""
    worked_match = re.search(
        r'\\section\{Worked examples\}(.*?)(?=\\subsection\{Red knots)',
        active,
        re.S,
    )
    assert worked_match, 'Worked-example orientation paragraph missing'
    worked = worked_match.group(1)
    outside = active[:worked_match.start()] + active[worked_match.end():]
    assert not re.search(r'glmmTMB|gllvmTMB|gllvm2lev', outside, re.I), (
        'Software-specific material appears outside the worked-example orientation'
    )
    assert re.search(
        r'\\texttt\{glmmTMB\}.*?\\texttt\{rr\(\)\}', worked, re.I | re.S
    ), 'Required glmmTMB/rr() methods statement missing'
    assert re.search(
        r'\\companionresource.*?\\texttt\{gllvmTMB\}', worked, re.I | re.S
    ), 'Required companion gllvmTMB statement missing'
    assert not re.search(
        r'\\begin\{(?:lstlisting|verbatim|minted)\}', active, re.I
    ), 'Software code listing remains in manuscript'

def selftest():
    assert private_hits('<a href="../MS/main.pdf">draft</a>')
    assert private_hits('https://www.overleaf.com/project/private-test')
    assert not private_hits('<a href="red-knots.html">Red knots</a>')
    allowed = r'''\section{Worked examples}
    \texttt{glmmTMB} uses \texttt{rr()}.
    \companionresource provides \texttt{gllvmTMB}.
    \subsection{Red knots}'''
    manuscript_software_scope(allowed)
    try:
        manuscript_software_scope(allowed + r'\section{Discussion} glmmTMB')
    except AssertionError:
        pass
    else:
        raise AssertionError('Software-scope positive control was not rejected')
    print('SELFTEST_PASS: privacy and software-scope positive controls detected')
def rows(name):
    with (ROOT/'analysis/results'/name).open() as f:return list(csv.DictReader(f))
def determinant(a):
    if len(a)==1:return a[0][0]
    return sum((-1)**j*a[0][j]*determinant([r[:j]+r[j+1:] for r in a[1:]]) for j in range(len(a)))
def analysis():
    expected=set(itertools.product(('red_knots','dogs','charr'),('glmmTMB','gllvmTMB')))
    acceptance=rows('acceptance.csv')
    core=[r for r in acceptance if r['dataset'] in ('red_knots','dogs','charr')]
    assert len(core)==6 and {(r['dataset'],r['engine']) for r in core}==expected,'Six selected fit verdicts required'
    for r in core:
        assert r['accepted'].lower()=='true',f"Unaccepted fit: {r['dataset']} {r['engine']}"
        assert r['optimizer_converged'].lower()=='true','Selected optimizer did not converge'
        assert r['pd_hessian'].lower()=='true','Selected fit Hessian failed'
        assert math.isfinite(float(r['raw_max_gradient'])) and float(r['raw_max_gradient'])<=.01,'Selected fit gradient exceeds declared threshold'
    mats={}
    for r in rows('covariance.csv'):
        key=(r['dataset'],r['engine'],r['tier'],r['part'])
        pair=(r['trait_row'].removeprefix('trait'),r['trait_col'].removeprefix('trait'))
        val=float(r['estimate']); assert math.isfinite(val),'Nonfinite covariance'
        m=mats.setdefault(key,{})
        assert pair not in m,'Duplicate covariance cell'
        m[pair]=val
    for dataset,engine in expected:
        for tier in ('B','W'):
            total=mats[dataset,engine,tier,'total'];shared=mats[dataset,engine,tier,'shared'];unique=mats[dataset,engine,tier,'unique']
            traits=sorted({a for a,b in total});n=3 if dataset=='charr' else 4
            assert len(traits)==n and len(total)==n*n,'Incomplete covariance matrix'
            for a,b in total:
                assert abs(total[a,b]-total[b,a])<1e-8,'Asymmetric covariance'
                assert abs(total[a,b]-shared[a,b]-unique[a,b])<1e-8,'Covariance does not reconstruct'
                if a!=b:assert abs(unique[a,b])<1e-10,'Unique covariance is not diagonal'
            for size in range(1,n+1):
                for subset in itertools.combinations(traits,size):
                    assert determinant([[total[a,b] for b in subset] for a in subset])>=-1e-8,'Covariance is not positive semidefinite'
    for r in rows('repeatability.csv'):
        a=r['trait'].removeprefix('trait'); key=(r['dataset'],r['engine'])
        b=mats[key+('B','total')][a,a];w=mats[key+('W','total')][a,a]
        assert b+w>0 and abs(float(r['repeatability'])-b/(b+w))<1e-8,'Repeatability mismatch'
    for r in rows('communalities.csv'):
        a=r['trait'].removeprefix('trait'); key=(r['dataset'],r['engine'],r['tier'])
        total=mats[key+('total',)][a,a]; shared=mats[key+('shared',)][a,a]
        assert total>0 and abs(float(r['communality'])-shared/total)<1e-8,'Communality mismatch'
    for dataset in ('red_knots','dogs','charr'):
        for tier in ('B','W'):
            a=mats[dataset,'glmmTMB',tier,'total'];b=mats[dataset,'gllvmTMB',tier,'total']
            assert a.keys()==b.keys() and max(abs(a[k]-b[k]) for k in a)<1e-5,'Selected engines disagree'
    dog_acceptance=[r for r in acceptance if r['dataset']=='dogs' and r['engine']=='glmmTMB']
    assert len(dog_acceptance)==1,'Dog temporal screen needs one selected fit receipt'
    annual=rows('dogs_temporal_residual_by_year.csv')
    lag_one=rows('dogs_temporal_residual_lag1.csv')
    assert len(annual)==36 and {r['trait'] for r in annual}=={
        'score_trainability','score_chasing','score_excitability','score_attachment_attention_seeking'
    },'Dog temporal annual grid is incomplete'
    assert {int(float(r['year_in_study'])) for r in annual}==set(range(9)),'Dog temporal years are incomplete'
    for r in annual:
        assert int(float(r['n_records']))==100,'Dog temporal annual count is wrong'
        assert all(math.isfinite(float(r[key])) for key in ('mean_residual','sd_residual','minimum_residual','maximum_residual')),'Dog temporal annual summary is nonfinite'
    assert len(lag_one)==4 and all(int(float(r['n_lag_pairs']))==800 for r in lag_one),'Dog lag-one grid is incomplete'
    assert all(math.isfinite(float(r['lag1_correlation'])) and abs(float(r['lag1_correlation']))<=1 for r in lag_one),'Dog lag-one summary is invalid'
    fixed=rows('dogs_fixed_effects.csv')
    fixed_traits={'score_trainability','score_chasing','score_excitability','score_attachment_attention_seeking'}
    assert len(fixed)==8 and {r['trait'] for r in fixed}==fixed_traits,'Dog fixed-effect table is incomplete'
    assert {r['effect'] for r in fixed}=={'expected_score_at_study_year_0','linear_change_per_study_year'},'Dog fixed-effect table is missing intercepts or year slopes'
    for r in fixed:
        estimate=float(r['estimate']); lower=float(r['lower_95_wald']); upper=float(r['upper_95_wald'])
        assert math.isfinite(estimate) and math.isfinite(lower) and math.isfinite(upper) and lower<estimate<upper,'Dog fixed-effect interval is invalid'
        assert r['engine']=='glmmTMB' and r['selected_attempt']=='glmmTMB_W_dispersion_BFGS','Dog fixed-effect provenance is wrong'
    red_fixed=rows('red_knots_fixed_effects.csv')
    red_traits={'mass','gizzard','BMR_W','exploration'}
    red_effects={'expected_value_at_year_0_diet_H','year_1_minus_year_0','diet_T_minus_diet_H'}
    assert len(red_fixed)==12 and {r['trait'] for r in red_fixed}==red_traits,'Red-knot fixed-effect table is incomplete'
    assert {r['effect'] for r in red_fixed}==red_effects and all(sum(r['trait']==trait for r in red_fixed)==3 for trait in red_traits),'Red-knot fixed-effect contrasts are incomplete'
    for r in red_fixed:
        estimate=float(r['estimate']); lower=float(r['lower_95_wald']); upper=float(r['upper_95_wald'])
        assert math.isfinite(estimate) and math.isfinite(lower) and math.isfinite(upper) and lower<estimate<upper,'Red-knot fixed-effect interval is invalid'
        assert r['engine']=='glmmTMB' and r['selected_attempt']=='glmmTMB_ml','Red-knot fixed-effect provenance is wrong'
    with (ROOT/'analysis/results/dogs_temporal_diagnostic_manifest.json').open() as f:
        temporal_manifest=json.load(f)
    assert temporal_manifest['record_type']=='descriptive_temporal_residual_screen','Dog temporal diagnostic has the wrong record type'
    assert temporal_manifest['selected_fit']['run_id']==dog_acceptance[0]['run_id'] and temporal_manifest['selected_fit']['fit_md5']==dog_acceptance[0]['fit_md5'],'Dog temporal diagnostic provenance does not match the selected fit'
    print('ANALYSIS_PASS: six accepted fits; covariance, repeatability, communality and engine agreement independently checked')
def privacy():
    tracked=subprocess.check_output(['git','ls-files','--','MS'],cwd=ROOT,text=True).strip()
    assert not tracked,'MS contains tracked files'
    ms=ROOT/'MS'; assert ms.is_dir(),'MS missing'
    for f in ms.rglob('*'):
        if f.is_file():
            assert subprocess.run(['git','check-ignore','-q',str(f)],cwd=ROOT).returncode==0,f'Manuscript file not ignored: {f.name}'
    site=ROOT/'tutorial'
    for f in site.rglob('*') if site.exists() else []:
        if f.suffix.lower() in {'.html','.qmd','.md','.yml','.yaml','.json','.r','.tex'} and f.is_file():
            assert not private_hits(f.read_text(errors='replace')),f'Private manuscript link in {f.relative_to(ROOT)}'
    print('PRIVACY_PASS: MS ignored/untracked; no private manuscript links in tutorial')

def lesson_inventory(root):
    """Check the Start-page lesson list against the authoritative sidebar."""
    config = (root/'_quarto.yml').read_text()
    sidebar_match = re.search(r'^  sidebar:\n(.*?)(?=^\S|\Z)', config, re.M | re.S)
    assert sidebar_match, 'Tutorial sidebar configuration missing'
    sidebar = re.findall(r'^\s+-\s+([\w-]+\.qmd)\s*$', sidebar_match.group(1), re.M)
    assert sidebar and sidebar[0] == 'index.qmd', 'Sidebar must begin with the Start page'
    chapters = sidebar[1:]
    assert len(chapters) == len(set(chapters)), 'Sidebar repeats a teaching chapter'
    assert all((root / chapter).exists() for chapter in chapters), 'Sidebar names a missing teaching chapter'

    index = (root/'index.qmd').read_text()
    inventory_match = re.search(r'^## Lessons\n(.*?)(?=^::: \{\.nav-footer\})', index, re.M | re.S)
    assert inventory_match, 'Start-page lesson inventory missing'
    inventory = inventory_match.group(1)
    listed = [Path(path).with_suffix('.qmd').name
              for path in re.findall(r'\]\(([^)#]+)\.html\)', inventory)]
    assert listed == chapters, (
        'Start-page lesson list and sidebar disagree: '
        f'sidebar={chapters}; start-page={listed}'
    )
    names = {
        11: 'eleven', 12: 'twelve', 13: 'thirteen', 14: 'fourteen',
        15: 'fifteen', 16: 'sixteen', 17: 'seventeen', 18: 'eighteen',
        19: 'nineteen', 20: 'twenty'
    }
    expected_count = names.get(len(chapters), str(len(chapters)))
    assert re.search(
        rf'\b{expected_count}\s+teaching chapters, plus this start page\b',
        inventory, re.I
    ), 'Start-page chapter count does not match the sidebar'
    return len(chapters)
def paper():
    # The dated revision is the active private manuscript.  Retain the older
    # fallback so the verifier remains usable on historical checkouts.
    base=next((candidate for candidate in (
        ROOT/'MS/revision-2026-09-07', ROOT/'MS/revision'
    ) if candidate.is_dir()), None)
    assert base is not None, 'No private manuscript revision directory found'
    pdf=base/'main.pdf'; tex=base/'main.tex';log=base/'main.log'
    assert pdf.exists() and pdf.stat().st_size>10000,'Missing/empty manuscript PDF'
    t=tex.read_text(); active=t.split(r'\end{document}')[0]
    active='\n'.join(line.split('%')[0] for line in active.splitlines())
    manuscript_software_scope(active)
    assert r'\boldsymbol{\Psi}_B' in active and r'\boldsymbol{\Psi}_W' in active, 'Required unique-variance notation missing'
    assert re.search(r'future',active,re.I) and re.search(r'simulat',active,re.I),'Future simulation discussion missing'
    assert re.search(r'\\includegraphics(?:\[[^\]]*\])?\{(?:[^}]*\/)?figure(?:-v2)?(?:\.(?:pdf|png))?\}',active),'Supplied figure reference missing'
    assert log.exists(),'LaTeX log missing'
    l=log.read_text(errors='replace')
    assert not re.search(r'LaTeX Warning: (?:Reference|Citation) .* undefined|There were undefined references|^! ',l,re.M),'LaTeX unresolved references or errors'
    txt=subprocess.check_output(['pdftotext',str(pdf),'-'],text=True)
    assert not re.search(r'\bTODO\b|\bTBD\b|INSERT RESULTS|PLACEHOLDER',txt,re.I),'Unfinished prompts in PDF'
    assert re.search(r'red knots?',txt,re.I) and re.search(r'dogs?',txt,re.I),'Both empirical examples required'
    print('PAPER_PASS: PDF exists, references resolved, required scope present')
def site():
    root=ROOT/'tutorial';out=root/'_site'
    srcs=list(root.glob('*.qmd')); assert len(srcs)>=9,'Fewer than nine chapter sources'
    htmls=[out/(f.stem+'.html') for f in srcs]
    for f in htmls:
        assert f.exists(),f'Unrendered chapter: {f.name}'
        content=f.read_text(errors='replace'); parser=Links(); parser.feed(content)
        if f.stem!='downloads':
            assert len(' '.join(parser.text).split())>=250,f'Insufficient chapter content: {f.name}'
        assert not re.search(r'INSERT RESULTS|\bTODO\b|\bPLACEHOLDER\b',' '.join(parser.text),re.I),f'Unfinished content: {f.name}'
        for link in parser.links:
            parts=urlsplit(link)
            if parts.scheme or parts.netloc or not parts.path:continue
            target=(out/unquote(parts.path.lstrip('/'))) if parts.path.startswith('/') else f.parent/unquote(parts.path)
            assert target.exists(),f'Broken resource in {f.name}: {parts.path}'
    for script in (ROOT/'analysis').glob('*.R'):
        if 'charr' in script.name.lower():
            continue
        for copy in (root/'downloads'/script.name, out/'downloads'/script.name):
            assert copy.exists() and copy.read_bytes()==script.read_bytes(),f'Missing or stale downloadable script: {script.name}'
    assert (out/'index.html').exists(),'Homepage absent'
    chapters=lesson_inventory(root)
    print(f'SITE_PASS: {len(htmls)} substantive rendered pages, {chapters} teaching chapters match sidebar and Start-page inventory, local resources resolve')
if __name__=='__main__':
    p=argparse.ArgumentParser();p.add_argument('--check',choices=['selftest','privacy','paper','site','analysis','all'],default='all');a=p.parse_args()
    try:
        for name in (['selftest','privacy','paper','site','analysis'] if a.check=='all' else [a.check]):globals()[name]()
    except (AssertionError,subprocess.CalledProcessError,FileNotFoundError,KeyError) as e:
        print('FAIL:',e,file=sys.stderr);sys.exit(1)
