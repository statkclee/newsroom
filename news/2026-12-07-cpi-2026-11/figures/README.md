그림은 `tools/chart.py` 가 `data/clean/cpi_monthly.csv` 에서 그린다. 다시 그리는 명령:

    .venv/bin/python tools/chart.py --csv data/clean/cpi_monthly.csv --x month --y yoy_published --by series \
      --series total=총지수 --series "core_ex_food_energy=식료품 · 에너지 제외" --accent core_ex_food_energy \
      --title "소비자물가 상승률 — 총지수와 식료품 · 에너지 제외 지수" --unit % \
      --source "자료: 국가데이터처 「2026년 11월 소비자물가동향」(2026. 12. 2.) · 전년동월비 · 2020=100" --out figures/cpi-yoy.svg
