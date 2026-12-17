# ustreasury_rates/lib/logs/logs.py
import datetime
import logging
import time
from typing import Any, Optional
from logging import StreamHandler

from pythonjsonlogger import jsonlogger  # type: ignore


allowed_scope_values = [
    "type",
    "http_version",
    "server",
    "client",
    "scheme",
    "method",
    "root_path",
    "path",
    "raw_path",
    "query_string",
    "headers",
    "path_params",
]


class CustomJsonFormatter(jsonlogger.JsonFormatter):
    def formatTime(self, record, datefmt=None):
        ct = self.converter(record.created)
        if datefmt:
            s = time.strftime(datefmt, ct)
        else:
            t = datetime.datetime.utcnow()
            s = t.isoformat(" ")
        return s

    def process_log_record(self, log_record):
        if "scope" in log_record:
            log_record["scope"] = {k: v for (k, v) in log_record.pop("scope").items() if k in allowed_scope_values}
        if "name" in log_record:
            log_record["module"] = log_record.pop("name")
        log_record["level"] = log_record.pop("levelname", "info").lower()
        log_record["msg"] = log_record.pop("message", "no message")
        log_record["time"] = log_record.pop("asctime", datetime.datetime.utcnow().isoformat(" "))
        return jsonlogger.JsonFormatter.process_log_record(self, log_record)


def setup_logging(level: int = logging.INFO, stream: Optional[Any] = None, json_formatting=True) -> Any:
    handler = StreamHandler(stream=stream)
    format_str = "%(message)%(levelname)%(name)%(asctime)"

    if json_formatting:
        formatter = CustomJsonFormatter(format_str)
        handler.setFormatter(formatter)

    handler.setLevel(level)
    # NOTE(JS): is this needed?
    # handler.propagate = False
    logging.basicConfig()
    logging.getLogger("sqlalchemy").setLevel(logging.CRITICAL)
    root_logger = logging.getLogger()
    root_logger.setLevel(level)
    root_logger.handlers = []
    root_logger.addHandler(handler)


def get_level_from_environment(environment: str) -> int:
    level: int = logging.DEBUG if environment in ["development"] else logging.INFO
    return level


def get_logger(name: str) -> logging.Logger:
    return logging.getLogger(name)
