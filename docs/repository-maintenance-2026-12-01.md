# GitHub repository maintenance — applied results

Date: 2026-12-01 (Asia/Seoul)

## Scope and preservation

All 17 repositories were inventoried before and after changes. Visibility remains 10 public and 7 private. No repository was deleted, re-created, archived, or made public. Existing README renewals, experiment records and GitHub Pages paths were retained.

## Repository names

| Previous | Current | Repository ID | Visibility |
|---|---|---:|---|
| Hanwoo_ranke | hanwoo-grade-prediction | 1382531272 | public |
| descarte_word | hidden-word-game | 1013524307 | private |
| - | number-sequence-memory-game | 1013569912 | private |

The old URLs were opened in the signed-in browser and redirected to the new canonical URLs. None of these three repositories had GitHub Pages or Actions workflows/runs at the time of migration. Relevant profile README, portfolio README, shared project metadata, role-specific JS, online resume and Hanwoo README references were updated. Existing external deployment addresses were not renamed. Local clones on other devices were not inspected or modified; GitHub repository redirects remain available.

## Applied metadata

Descriptions and Topics were saved through the signed-in browser, then independently read back from GitHub. 16 populated repositories have descriptions and 74 total Topic assignments. The empty private R repository has no About editor in its empty-repository UI and was not initialized merely to edit metadata.

| Repository | Visibility | Description | Topics |
|---|---|---|---|
| Ryemso | public | Data / Product Analyst 김동현 \| 서비스 로그 분석·데이터 검증·AI/ML 프로젝트·학습 기록 | data-analytics, learning-notes, machine-learning, portfolio |
| R | private | 비어 있는 저장소 유지 — 메타데이터 미설정 | 미설정 |
| tableau-cardgame | private | Tableau 학습용 카드 기억 게임 \| JavaScript 사용자 인터랙션·웹 애플리케이션 | javascript, memory-game, tableau, web-development |
| hidden-word-game | private | Hidden Word Game \| 단어 찾기·사용자 인터랙션·사운드 이스터에그를 구현한 웹 게임 | javascript, web-development, word-game |
| number-sequence-memory-game | private | 숫자 순서 기억 게임 \| HTML·JavaScript 기반 기억력 게임 프로젝트 기록 | javascript, memory-game, web-development |
| heat-demand-forecasting | public | 기상·지사 데이터를 활용한 열수요 시계열 예측 \| CNN-BiLSTM·누수 방지 전처리·검증 기록 | data-validation, deep-learning, forecasting, tensorflow, time-series |
| cognitive-impairment-prediction | public | 50세 이상 인지장애 경험 여부 예측 \| 불균형 분류·Optuna·앙상블·임계값 조정 | classification, imbalanced-data, machine-learning, optuna, scikit-learn |
| code_test | private | Python·SQL 코딩테스트 학습 기록 \| 백준·프로그래머스 풀이·재귀 CTE \| BaekjoonHub 자동 업로드 | algorithms, coding-test, problem-solving, python, sql |
| The-Liquidation-of-Penny | public | 투자·청산 테마 브라우저 로그라이트 게임 \| 6개 챕터·보스 패턴·이벤트 로깅·회귀 테스트 | browser-game, game-analytics, game-development, javascript, roguelite |
| Portpolio | public | 김동현의 Data / Product Analytics · AI/ML · FDE 포트폴리오와 직무별 온라인 이력서 | data-analytics, github-pages, machine-learning, portfolio, resume |
| Binance_Auto | private | 멀티 타임프레임 백테스트·AI 투자위원회 연구 \| Python 데이터 파이프라인·모의매매·실거래 비활성 | backtesting, data-engineering, paper-trading-simulator, python, quantitative-research |
| olist-ecommerce-analytics | public | Olist 이커머스 고객·판매자·배송 분석 \| n:n JOIN 검증·고객 유지·비즈니스 인사이트 | business-analytics, data-analysis, ecommerce, pandas, tableau |
| lendingclub-credit-risk | public | LendingClub 신용위험 분류 \| 데이터 누수 점검·불균형 학습·모델 비교·SHAP | classification, credit-risk, machine-learning, shap, xgboost |
| hanwoo-grade-prediction | public | 한우 최종 등급 예측 \| 개체·혈통·기상 피처·누수 점검·CatBoost/XGBoost 앙상블 | catboost, classification, feature-engineering, machine-learning, xgboost |
| cat_hero_boss_reward | public | 보스 보상 스크린샷 OCR → 사용자 확인·수정 → 기록·분배·정산 \| 보상 분포 분석용 데이터 수집·Supabase·웹/Windows | computer-vision, data-collection, ocr, python, supabase |
| my_little_office | public | Codex CLI·Python·SQLite 기반 AI 업무 실행 시스템 \| 작업 배정·상태 관리·승인·검증 | ai-agents, codex, python, sqlite, workflow-automation |
| Port-Problem-Solving | private | 항만 선박 식별 Entity Matching 연구 \| 후보 검색·E5 임베딩·재순위·그룹 검증 | embeddings, entity-matching, information-retrieval, machine-learning, reranking |

## Main profile

- Name: 김동현 — Data / Product Analyst (profile display uses a vertical separator).
- Bio: 서비스 로그의 기준을 검증하고, 분석을 제품·사업 의사결정으로 연결합니다. Python · SQL · MongoDB · Product Analytics · AI/ML
- Website: https://ryemso.github.io/Portpolio/
- LinkedIn: existing destination from the README retained and added to the social profile field.
- Pinned order, saved and reloaded: Portpolio → Ryemso → olist-ecommerce-analytics → lendingclub-credit-risk → my_little_office → cat_hero_boss_reward.

The profile repository supplies the public DARE and vessel-matching case studies. Private original research remains private.

## Automation verification and repair

| Repository | Result | Evidence |
|---|---|---|
| Portpolio | Pages build and deployment success after link/archive/asset-version changes | [run 46571193147](https://github.com/ryemso/Portpolio/actions/runs/46571193147) |
| cat_hero_boss_reward | validate and deploy both success | [run 46571112873](https://github.com/ryemso/cat_hero_boss_reward/actions/runs/46571112873) |
| my_little_office | check and deploy both success | [run 46571115236](https://github.com/ryemso/my_little_office/actions/runs/46571115236) |
| Binance_Auto | existing latest backtest-tests success; trading settings unchanged | [run 46564787913](https://github.com/ryemso/Binance_Auto/actions/runs/46564787913) |
| The-Liquidation-of-Penny | existing latest Pages deployment success | [run 46564778216](https://github.com/ryemso/The-Liquidation-of-Penny/actions/runs/46564778216) |
| code_test | BaekjoonHub history and upload target preserved; latest auto-upload found on 2026-11-30 | commit b4f127515c772f2c8ac85cac40cf69b34a3357a0 |

Cat Hero's existing Playwright 1.56.1 rejected the newer ubuntu-latest OS (Ubuntu 26.04); both workflow runners were pinned to ubuntu-24.04. Python tests, web build, calculation tests, browser OCR/CRUD tests, packaging and deployment then passed.

My Little Office's existing manifest check failed because the preceding README-only commit did not update office-release.json. The README SHA-256 was refreshed without replacing code, docs or runtime records. Manifest, component, tests and deploy then passed.

A new Baekjoon/Programmers submission was not made. Browser-extension configuration and local Git remotes on other devices were not end-to-end tested.

## Browser rendering

- Portfolio analyst, AI, strategy and FDE buttons changed the hero and main case successfully; no horizontal overflow at the user's normal browser viewport.
- Resume analyst, growth, ML and FDE tabs displayed their corresponding project sets successfully; no horizontal overflow at that viewport.
- The Project Archive initially created cards without appending them to its grid. Added root.append(card), retaining existing data and role-specific descriptions.
- Latest deployed page displayed 15 archive cards; AI Agent filter displayed My Little Office and Binance Auto; clearing the filter restored all 15 cards.
- Archive links use all three new repository URLs. Asset query versions were refreshed to prevent previously cached JavaScript from hiding the fix.

## Remaining limitations

- R Description and Topics remain unset: the repository is still empty and private, in accordance with the existing maintenance plan's no-initialization rule.
- Fresh BaekjoonHub submission and external-device clone updates are outside the performed verification.
- PDF/DOCX copies outside these repositories were not rewritten; old repository redirects remain available.
