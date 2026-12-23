# Builds the kmle_*.csv files from https://jeehp.org/upload/media/jeehp-19-33-dataset1.xlsx
# (Kim, Kang and Park, 2022, CC BY 4.0). Panelist initials are replaced by codes.
# Usage: python3 convert_kmle.py <output folder>
import openpyxl,csv,sys
wb=openpyxl.load_workbook('data-raw/download/jeehp-19-33-dataset1.xlsx',data_only=True); out=sys.argv[1]
S=wb.worksheets
ids=[c.value for c in S[0][2][1:15]]
key={k:'P%02d'%(i+1) for i,k in enumerate(ids)}
w=csv.writer(open(out+'/kmle_ratings.csv','w',newline='')); w.writerow(['round','item']+list(key.values())+['p_value'])
for r in range(5):
    assert [c.value for c in S[r][2][1:15]]==ids
    n=0
    for row in S[r].iter_rows(min_row=3,values_only=True):
        if str(row[0]).strip().isdigit() and str(row[1]) in ("0","1"): w.writerow([r+1,int(row[0])]+[int(v) if v is not None else "" for v in row[1:15]]+[row[16]]); n+=1
    print(r+1,n)
w=csv.writer(open(out+'/kmle_failure.csv','w',newline='')); w.writerow(['score_pct','cum_fail_pct'])
for row in S[6].iter_rows(min_row=2,values_only=True):
    if row[0] is not None: w.writerow(row[:2])
w=csv.writer(open(out+'/kmle_hofstee.csv','w',newline='')); w.writerow('panelist cut_min_pre cut_min_post cut_max_pre cut_max_post pass_min_pre pass_min_post pass_max_pre pass_max_post'.split())

for row in S[7].iter_rows(min_row=4,values_only=True):
    if row[0] in key: w.writerow([key[row[0]]]+list(row[1:9]))

