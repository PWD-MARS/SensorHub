CREATE TABLE IF NOT EXISTS sensors.test_sensor_repair_dates
(
    repair_date_uid integer NOT NULL GENERATED ALWAYS AS IDENTITY primary key,
    sensor_serial integer not null,
    repair_status text not null,
    repair_date date not null,
    repair_lookup_uid integer not null
)