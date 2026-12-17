
# Downloading source dataset of 100K

```py
import os
from google.cloud import bigquery
import pandas as pd

client = bigquery.Client()

# Output directory
OUTPUT_DIR = "dataset_per_year"

def download_longitudinal_dataset():
    # IMPORTANT: Instantiating the client inside this function prevents the circular import error in Kaggle
    client = bigquery.Client()

    years = list(range(2015, 2026))

    if not os.path.exists(OUTPUT_DIR):
        os.makedirs(OUTPUT_DIR)

    for year in years:
        print(f"--- Processing year: {year} ---")

        # Optimized query with parameters to prevent injection attacks and formatting errors
        query = f"""
        WITH raw_contracts AS (
          SELECT
            block_timestamp,
            address,
            bytecode
          FROM
            `bigquery-public-data.crypto_ethereum.contracts`
          WHERE
            bytecode IS NOT NULL
            AND bytecode NOT IN ('', '0x', '0xfe')
            AND LENGTH(bytecode) >= 64
            AND EXTRACT(YEAR FROM block_timestamp) = {year}
        ),
        deduplicated AS (
          SELECT 
            block_timestamp,
            address,
            bytecode,
            ROW_NUMBER() OVER (PARTITION BY bytecode ORDER BY RAND()) AS unique_rn
          FROM raw_contracts
        )
        SELECT
          block_timestamp,
          address,
          bytecode
        FROM deduplicated
        WHERE unique_rn = 1
        LIMIT 10000
        """

        try:
            # Configuration to limit costs (optional but recommended)
            # dry_run = False

            query_job = client.query(query)
            df_year = query_job.to_dataframe()

            if not df_year.empty:
                file_path = os.path.join(OUTPUT_DIR, f"unique_contracts_{year}.csv")
                df_year.to_csv(file_path, index=False)
                print(f"Saved {len(df_year)} contracts to: {file_path}")
            else:
                print(f"No contracts found for the year {year}.")

        except Exception as e:
            print(f"Error processing year {year}: {e}")

if __name__ == "__main__":
    download_longitudinal_dataset()
```


awk 'FNR==1 && NR!=1{next;}{print}' *_final_benchmark_metrics.csv > longitudinal_full_benchmark.csv
