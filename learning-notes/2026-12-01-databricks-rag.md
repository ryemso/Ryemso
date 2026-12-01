# Databricks, RAG & Context Engineering 학습 기록

- 학습일: 2026-12-01
- 학습 형태: AI와의 질의응답 및 기존 프로젝트 경험과의 비교
- 상태: 개념 및 적용 구조 학습. Databricks 직접 실행 및 독립 RAG 파이프라인 구현은 아직 검증하지 않음.

## 1. Databricks A–Z

Databricks는 데이터 수집, 저장, 변환, 분석, 머신러닝 및 AI 운영을 통합하는 클라우드 데이터 플랫폼이다. 프로그래밍 언어나 단일 데이터베이스가 아니다.

### 데이터 구조와 주요 기술

| 개념 | 학습 내용 |
|---|---|
| Database | 서비스 운영 및 데이터 조회·수정 |
| Data Warehouse | 분석 중심의 데이터 저장 및 조회 |
| Data Lake | 다양한 원천 데이터를 유연하게 저장 |
| Lakehouse | 레이크의 유연성과 웨어하우스의 관리·분석 기능 결합 |
| Delta Lake | Parquet와 트랜잭션 로그 기반 테이블 관리, ACID, Time Travel, MERGE, 스키마 관리 |
| Spark | Driver, Executor, Partition, Task 기반 분산 처리 |
| PySpark | Python에서 Spark를 사용하는 API; Lazy Evaluation 및 Action |
| Photon | 지원되는 쿼리 연산을 가속하는 실행 엔진 |
| Workspace / Notebook | Python·SQL 기반 대화형 개발 및 분석 |
| Compute / SQL Warehouse | 데이터 처리 및 SQL 실행 자원 |
| Unity Catalog | catalog.schema.table 구조, 권한, 계보, 감사 및 자산 관리 |
| Lakeflow | 데이터 수집·변환 및 작업 스케줄링 |
| AI/BI / Genie | 대시보드와 자연어 기반 데이터 분석 |
| MLflow | 실험 파라미터, 평가 지표, 모델 버전 관리 |
| Model Serving | 모델을 서비스에서 사용할 수 있도록 배포 |
| Mosaic AI | 생성형 AI 및 에이전트 개발·운영 관련 기능 |
| Lakebase | PostgreSQL 기반 운영용 데이터베이스 |

### 데이터 처리 흐름

```mermaid
flowchart TD
 A[DB / API / CSV / Logs] --> B[Bronze: 원천 적재]
 B --> C[Silver: 정제 및 검증]
 C --> D[Gold: 비즈니스 데이터 마트]
 D --> E[SQL / BI]
 D --> F[MLflow / ML]
 D --> G[AI Agent]
```

Medallion Architecture는 데이터 품질을 단계적으로 높이는 설계 패턴이다. ETL은 변환 후 적재, ELT는 적재 후 변환하는 방식이다. Batch는 데이터를 모아서 처리하고 Streaming은 지속적으로 유입되는 데이터를 증분 처리한다.

Spark는 분산 처리와 확장성에 유리하지만 작은 데이터에는 Pandas가 더 효율적일 수 있다. Databricks는 AWS, Azure, GCP 등의 환경에서 제공되며 컴퓨팅과 저장소를 분리할 수 있다. 비용은 제품, DBU, 클라우드 구성, 저장소 및 네트워크 등에 따라 달라진다.

### 기존 경험과의 연결

| 기존 경험 | Databricks에서 확장할 영역 |
|---|---|
| IFTTT · Google Sheets 자동 데이터 적재 | Lakeflow 기반 수집 및 자동화 |
| Jupyter Notebook · Colab | Databricks Notebook |
| SQL DB · MongoDB 조회 및 분석 | Databricks SQL 및 데이터 적재 |
| Python · Pandas | PySpark 데이터 처리 |
| Spark 분산 처리 개념 이해 | 실제 분산 처리 환경 활용 |
| 머신러닝 및 딥러닝 | Databricks ML |
| 반복 실험 및 모델 성능 검증 | MLflow 실험 추적 |

기존 업무 역량은 플랫폼 전환의 기반이지만 제품별 사용 경험을 대체하지 않는다. 특히 IFTTT 자동화는 기업용 Lakeflow 구축 경험과 동일하지 않으며, Spark 개념 이해는 PySpark 실습 경험과 구분한다.

### 실습 계획: 기존 Olist 분석 재현

1. Free Edition에서 Notebook 생성 및 공개 CSV 적재.
2. Bronze 원천 테이블, Silver 정제 테이블, Gold 분석 테이블 구성.
3. PySpark 조인·필터·집계와 Delta Table 저장.
4. SQL로 배송 기간과 평점, 주문·결제 지표 분석.
5. 기존 분석 결과와 비교하여 조인 중복 및 지표 정의 검증.
6. 대시보드, Jobs 자동화 및 MLflow 실험 관리로 확장.

아래는 학습용 예시이며 실행 검증 결과가 아니다.

```python
from pyspark.sql import functions as F

df = spark.table("samples.nyctaxi.trips")
summary = (
    df.filter(F.col("fare_amount") > 0)
      .groupBy("pickup_zip")
      .agg(F.count("*").alias("trip_count"),
           F.sum("fare_amount").alias("total_fare"))
)
display(summary)
```

## 2. RAG (Retrieval-Augmented Generation)

RAG는 질문과 관련된 외부 정보를 검색하고, 그 결과를 LLM의 입력 맥락에 포함하여 답변을 생성하는 방식이다. 목표는 답변의 정확성, 최신성, 도메인 적합성 및 근거성을 높이는 것이다. 검색 품질과 결과 검증이 중요하며 환각을 완전히 제거하지는 않는다.

```mermaid
flowchart LR
 Q[사용자 질문] --> R[관련 정보 검색]
 S[문서 / GitHub / DB / API / Web] --> R
 R --> C[검색 결과 및 질문으로 컨텍스트 구성]
 C --> L[LLM]
 L --> A[근거 기반 답변]
```

- 단순히 고정 참고자료를 프롬프트에 첨부하는 것은 컨텍스트 제공이며, 반드시 RAG인 것은 아니다.
- RAG의 핵심은 질문에 관련된 정보의 검색과 생성 과정에서의 활용이다.
- Vector DB, 임베딩, 문서 Chunking은 대표적인 구현 선택지이지 모든 RAG의 필수 조건은 아니다.
- 키워드 검색, SQL, API, 메타데이터 검색 등도 활용할 수 있다.

## 3. 기존 AI Agent 활용 방식과 연결

기존에 AI Agent에게 GitHub 프로젝트, Google Drive 문서, 채용공고 등 외부 자료를 확인하고 요구사항에 맞는 결과물을 생성·검증하도록 지시하는 업무 방식을 사용했다.

실제로 질문과 관련된 외부 자료를 검색하여 생성 단계에 활용하는 경우 RAG 기반 활용에 해당할 수 있다. 그러나 이를 독립적인 RAG 시스템 직접 개발 경험으로 주장하지 않는다.

| 개념 | 의미 및 현재 경험과의 관계 |
|---|---|
| Prompt Engineering | 목적과 요구사항을 명확하게 지시 |
| Context Engineering | 참고자료, 실행 환경, 제약, 도구, 검증 기준 구성 |
| RAG 활용 | 검색된 외부 근거를 생성 과정에 사용 |
| AI Agent Workflow | 도구를 연계한 다단계 작업 및 검증 |
| Agentic RAG | 에이전트가 검색 여부·방법·추가 검색을 판단하는 구조 |
| RAG Pipeline 개발 | 검색·컨텍스트 구성·생성을 직접 구현하는 별도의 개발 역량 |
| Fine-tuning | 모델 파라미터 추가 학습; RAG와 별개 |

### 향후 구현 계획

공개 GitHub 프로젝트 문서를 활용한 포트폴리오 질의응답 시스템을 구성한다. 문서 수집, 검색 인덱스, 관련 자료 검색, 출처 포함 답변 생성, 검색 및 답변 품질 평가를 구현한다. 필요 시 키워드 및 벡터 검색을 비교한다.

## 4. 이력서 및 포트폴리오 적용 기준

- Databricks: 플랫폼 및 Lakehouse 구조 이해, Python·SQL·자동 적재·ML 경험 기반 적용 역량. 직접 실습 검증 전에는 사용 경험으로 표기하지 않음.
- Apache Spark: 분산 처리 개념 이해.
- RAG: 검색 증강 생성 구조 이해 및 외부 정보 검색 기반 AI 활용 경험. 독립 파이프라인 구축 경험은 구현 후 표기.
- Context Engineering / AI Agent: 업무 목적, 참고자료, 도구, 실행 지침, 평가 기준을 구성하고 결과를 검증하는 활용 경험.

Databricks 실습 이후에는 실제 수행한 범위에 한하여 기초 활용 경험을 기재하고, RAG 프로젝트 구현 이후에는 검색 방식과 평가 결과를 근거로 기술한다.

## 5. 핵심 학습 결론

새로운 기술 이름을 아는 것과 해당 기술을 직접 운영한 경험은 다르다. 기존 데이터 분석·자동화·모델링 및 AI 활용 경험은 새로운 플랫폼으로 전환할 수 있는 기반이며, 실제 실행과 결과 검증을 통해 이를 증명하는 것이 중요하다.

## 참고 학습 자료

- [Databricks Documentation](https://docs.databricks.com/)
- [Databricks Free Edition](https://www.databricks.com/learn/free-edition)
- [Apache Spark / PySpark](https://spark.apache.org/docs/latest/api/python/)
- [Delta Lake](https://docs.delta.io/)
- [MLflow](https://mlflow.org/docs/latest/)
- [RAG 원 논문 (Lewis et al., 2020)](https://arxiv.org/abs/2005.11401)

이 문서는 대화 내용을 학습 노트 형태로 재구성한 것으로, 전체 대화 원문이나 실습 완료 보고서가 아니다.
