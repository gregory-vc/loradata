import csv
import sqlite3
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
DATA_DIR = ROOT / "chapter4" / "superset" / "data"
DB_PATH = DATA_DIR / "lorawan_superset.db"

TABLES = {
    "lorawan_long": DATA_DIR / "lorawan_superset_dataset.csv",
    "node_coordinates": DATA_DIR / "node_coordinates.csv",
    "node_summary": DATA_DIR / "node_summary.csv",
}

INTEGER_COLUMNS = {"timestamp", "hour", "distance_m", "observations"}
REAL_COLUMNS = {
    "temp",
    "hum",
    "bar",
    "rain",
    "rssi",
    "snr",
    "latitude",
    "longitude",
    "avg_rssi",
    "avg_snr",
    "min_rssi",
    "max_rssi",
    "missing_rate",
    "cor_temp",
    "cor_hum",
    "cor_bar",
    "cor_rain",
}


def column_type(name):
    if name in INTEGER_COLUMNS:
        return "INTEGER"
    if name in REAL_COLUMNS:
        return "REAL"
    return "TEXT"


def typed_value(name, value):
    if value in {"", "NA", "NaN", "null", "NULL"}:
        return None
    if name in INTEGER_COLUMNS:
        return int(float(value))
    if name in REAL_COLUMNS:
        return float(value)
    return value


def load_csv(connection, table_name, path):
    with path.open("r", encoding="utf-8", newline="") as handle:
        reader = csv.DictReader(handle)
        columns = reader.fieldnames
        connection.execute(f'DROP TABLE IF EXISTS "{table_name}"')
        column_sql = ", ".join(f'"{name}" {column_type(name)}' for name in columns)
        connection.execute(f'CREATE TABLE "{table_name}" ({column_sql})')
        placeholders = ", ".join("?" for _ in columns)
        column_names = ", ".join(f'"{name}"' for name in columns)
        insert_sql = f'INSERT INTO "{table_name}" ({column_names}) VALUES ({placeholders})'
        rows = ([typed_value(name, row[name]) for name in columns] for row in reader)
        connection.executemany(insert_sql, rows)


def create_views(connection):
    connection.execute("DROP VIEW IF EXISTS daily_network")
    connection.execute(
        """
        CREATE VIEW daily_network AS
        SELECT
            date,
            AVG(rssi) AS avg_rssi,
            AVG(snr) AS avg_snr,
            AVG(temp) AS avg_temp,
            AVG(hum) AS avg_hum,
            AVG(bar) AS avg_bar,
            SUM(rain) AS total_rain,
            COUNT(rssi) AS rssi_observations,
            COUNT(DISTINCT node_id) AS active_nodes
        FROM lorawan_long
        GROUP BY date
        ORDER BY date
        """
    )


def main():
    DATA_DIR.mkdir(parents=True, exist_ok=True)
    if DB_PATH.exists():
        DB_PATH.unlink()
    with sqlite3.connect(DB_PATH) as connection:
        for table_name, path in TABLES.items():
            if not path.exists():
                raise FileNotFoundError(path)
            load_csv(connection, table_name, path)
        create_views(connection)
        connection.commit()
    print(DB_PATH)


if __name__ == "__main__":
    main()
