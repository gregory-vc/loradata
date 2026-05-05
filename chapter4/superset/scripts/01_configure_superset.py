import json
import uuid
from datetime import datetime

from superset.app import create_app

DATABASE_NAME = "LoRaWAN SQLite"
SQLALCHEMY_URI = "sqlite:////app/project/data/lorawan_superset.db"
DASHBOARD_TITLE = "LoRaWAN RSSI Superset Dashboard"
DASHBOARD_SLUG = "lorawan-rssi-superset"


def temporal_filter(column):
    return {
        "clause": "WHERE",
        "subject": column,
        "operator": "TEMPORAL_RANGE",
        "comparator": "No filter",
        "expressionType": "SIMPLE",
    }


def metric(label, expression):
    return {"label": label, "expressionType": "SQL", "sqlExpression": expression}


def chart_params(dataset_id, viz_type, values):
    params = {
        "datasource": f"{dataset_id}__table",
        "viz_type": viz_type,
        "extra_form_data": {},
        "dashboards": [],
    }
    params.update(values)
    return json.dumps(params, ensure_ascii=False)


def create_columns(table):
    column_specs = [
        ("timestamp", "INTEGER", False, True, False),
        ("timestamp_utc", "DATETIME", True, True, True),
        ("date", "DATE", True, True, True),
        ("hour", "INTEGER", False, True, True),
        ("temp", "REAL", False, True, False),
        ("hum", "REAL", False, True, False),
        ("bar", "REAL", False, True, False),
        ("rain", "REAL", False, True, False),
        ("rain_flag", "TEXT", False, True, True),
        ("node", "TEXT", False, True, True),
        ("node_id", "TEXT", False, True, True),
        ("rssi", "REAL", False, True, False),
        ("snr", "REAL", False, True, False),
        ("latitude", "REAL", False, True, False),
        ("longitude", "REAL", False, True, False),
        ("distance_m", "INTEGER", False, True, True),
        ("distance_group", "TEXT", False, True, True),
        ("quality", "TEXT", False, True, True),
    ]
    for name, data_type, is_dttm, filterable, groupby in column_specs:
        table.columns.append(
            TableColumn(
                column_name=name,
                type=data_type,
                is_dttm=is_dttm,
                filterable=filterable,
                groupby=groupby,
            )
        )


def create_metrics(table):
    metric_specs = [
        ("count", "COUNT(*)"),
        ("avg_rssi", "AVG(rssi)"),
        ("avg_snr", "AVG(snr)"),
        ("avg_temp", "AVG(temp)"),
        ("total_rain", "SUM(rain)"),
        ("active_nodes", "COUNT(DISTINCT node_id)"),
        ("missing_rssi_rate", "AVG(CASE WHEN rssi IS NULL THEN 1.0 ELSE 0.0 END)"),
    ]
    for name, expression in metric_specs:
        table.metrics.append(SqlMetric(metric_name=name, expression=expression, metric_type="sql"))


def make_chart(name, viz_type, table, params):
    return Slice(
        slice_name=name,
        viz_type=viz_type,
        datasource_id=table.id,
        datasource_type="table",
        datasource_name=table.table_name,
        params=chart_params(table.id, viz_type, params),
        uuid=uuid.uuid4(),
    )


def position_for(charts):
    rows = []
    position = {
        "ROOT_ID": {"type": "ROOT", "id": "ROOT_ID", "children": ["GRID_ID"]},
        "GRID_ID": {"type": "GRID", "id": "GRID_ID", "parents": ["ROOT_ID"], "children": []},
        "DASHBOARD_VERSION_KEY": "v2",
    }
    for row_index, row_charts in enumerate(charts):
        row_id = f"ROW-{row_index + 1}"
        rows.append(row_id)
        position["GRID_ID"]["children"].append(row_id)
        position[row_id] = {
            "type": "ROW",
            "id": row_id,
            "parents": ["ROOT_ID", "GRID_ID"],
            "children": [],
            "meta": {"background": "BACKGROUND_TRANSPARENT"},
        }
        for chart in row_charts:
            item_id = f"CHART-{chart.id}"
            position[row_id]["children"].append(item_id)
            position[item_id] = {
                "type": "CHART",
                "id": item_id,
                "parents": ["ROOT_ID", "GRID_ID", row_id],
                "children": [],
                "meta": {
                    "chartId": chart.id,
                    "sliceName": chart.slice_name,
                    "uuid": str(chart.uuid),
                    "width": 4 if len(row_charts) == 3 else 6,
                    "height": 42,
                },
            }
    return json.dumps(position)


def main():
    app = create_app()
    with app.app_context():
        global db, SqlaTable, SqlMetric, TableColumn, Database, Dashboard, Slice
        from superset import db
        from superset.connectors.sqla.models import SqlaTable, SqlMetric, TableColumn
        from superset.models.core import Database
        from superset.models.dashboard import Dashboard
        from superset.models.slice import Slice

        db.session.query(Dashboard).filter_by(slug=DASHBOARD_SLUG).delete(synchronize_session=False)
        db.session.query(Slice).filter(Slice.slice_name.like("LoRaWAN %")).delete(synchronize_session=False)
        db.session.query(SqlaTable).filter_by(table_name="lorawan_long").delete(synchronize_session=False)
        db.session.query(Database).filter_by(database_name=DATABASE_NAME).delete(synchronize_session=False)
        db.session.commit()

        database = Database(
            database_name=DATABASE_NAME,
            sqlalchemy_uri=SQLALCHEMY_URI,
            expose_in_sqllab=True,
            allow_ctas=False,
            allow_cvas=False,
            allow_dml=False,
        )
        db.session.add(database)
        db.session.flush()

        table = SqlaTable(
            table_name="lorawan_long",
            database=database,
            main_dttm_col="timestamp_utc",
            filter_select_enabled=True,
            fetch_values_predicate=None,
        )
        db.session.add(table)
        db.session.flush()
        create_columns(table)
        create_metrics(table)
        db.session.flush()

        charts = [
            make_chart(
                "LoRaWAN Avg RSSI",
                "big_number_total",
                table,
                {
                    "metric": "avg_rssi",
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "header_font_size": 0.34,
                    "subheader_font_size": 0.14,
                    "y_axis_format": ".2f",
                    "time_format": "smart_date",
                },
            ),
            make_chart(
                "LoRaWAN Active Nodes",
                "big_number_total",
                table,
                {
                    "metric": "active_nodes",
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "header_font_size": 0.34,
                    "subheader_font_size": 0.14,
                    "y_axis_format": "SMART_NUMBER",
                    "time_format": "smart_date",
                },
            ),
            make_chart(
                "LoRaWAN Total Rain",
                "big_number_total",
                table,
                {
                    "metric": "total_rain",
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "header_font_size": 0.34,
                    "subheader_font_size": 0.14,
                    "y_axis_format": ".1f",
                    "time_format": "smart_date",
                },
            ),
            make_chart(
                "LoRaWAN Daily RSSI",
                "echarts_timeseries_line",
                table,
                {
                    "x_axis": "timestamp_utc",
                    "time_grain_sqla": "P1D",
                    "x_axis_sort_asc": True,
                    "metrics": ["avg_rssi"],
                    "groupby": [],
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "row_limit": 10000,
                    "truncate_metric": True,
                    "show_empty_columns": True,
                    "comparison_type": "values",
                    "annotation_layers": [],
                    "forecastPeriods": 10,
                    "forecastInterval": 0.8,
                    "color_scheme": "supersetColors",
                    "seriesType": "echarts_timeseries_line",
                    "only_total": True,
                    "markerSize": 4,
                    "show_legend": True,
                    "legendType": "scroll",
                    "legendOrientation": "top",
                    "x_axis_time_format": "smart_date",
                    "rich_tooltip": True,
                    "tooltipTimeFormat": "smart_date",
                    "y_axis_format": ".2f",
                    "truncateXAxis": True,
                    "y_axis_bounds": [None, None],
                },
            ),
            make_chart(
                "LoRaWAN RSSI by Node",
                "echarts_timeseries_bar",
                table,
                {
                    "x_axis": "node_id",
                    "metrics": ["avg_rssi"],
                    "groupby": [],
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "order_desc": False,
                    "row_limit": 10000,
                    "truncate_metric": True,
                    "show_empty_columns": True,
                    "comparison_type": "values",
                    "annotation_layers": [],
                    "orientation": "horizontal",
                    "color_scheme": "supersetColors",
                    "only_total": True,
                    "show_legend": False,
                    "legendType": "scroll",
                    "legendOrientation": "top",
                    "x_axis_time_format": "smart_date",
                    "rich_tooltip": True,
                    "tooltipTimeFormat": "smart_date",
                    "y_axis_format": ".2f",
                    "truncateXAxis": True,
                    "y_axis_bounds": [None, None],
                },
            ),
            make_chart(
                "LoRaWAN Observations Table",
                "table",
                table,
                {
                    "query_mode": "raw",
                    "groupby": [],
                    "time_grain_sqla": "P1D",
                    "temporal_columns_lookup": {"timestamp_utc": True, "date": True},
                    "all_columns": ["timestamp_utc", "node_id", "distance_m", "temp", "rain", "rssi", "snr", "quality"],
                    "percent_metrics": [],
                    "adhoc_filters": [temporal_filter("timestamp_utc")],
                    "order_by_cols": [],
                    "row_limit": 100,
                    "server_page_length": 10,
                    "order_desc": True,
                    "table_timestamp_format": "smart_date",
                    "show_cell_bars": True,
                    "color_pn": True,
                    "allow_render_html": True,
                },
            ),
        ]
        for chart in charts:
            db.session.add(chart)
        db.session.flush()

        dashboard = Dashboard(
            dashboard_title=DASHBOARD_TITLE,
            slug=DASHBOARD_SLUG,
            published=True,
            position_json=position_for([charts[:3], charts[3:5], charts[5:]]),
            json_metadata=json.dumps({"label_colors": {}, "refresh_frequency": 0}),
            css="",
            uuid=uuid.uuid4(),
        )
        dashboard.slices = charts
        db.session.add(dashboard)
        db.session.commit()
        print(f"/superset/dashboard/{dashboard.id}/")


if __name__ == "__main__":
    main()
