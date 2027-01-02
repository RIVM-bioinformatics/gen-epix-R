"""Describe the Gen-EpiX classes that the clients use, as JSON.

This script runs in the Python environment of ``gen-epix-api``, with a snapshot
of the recorded revision on ``sys.path``. ``generate_from_api.py`` calls it.
"""

from __future__ import annotations

import collections.abc
import enum
import importlib
import inspect
import json
import sys
import types
import typing
import uuid
from datetime import date, datetime
from decimal import Decimal

import annotated_types
from pydantic import BaseModel

APPS = ("commondb", "casedb", "seqdb", "omopdb")
MARKER = "API_DESCRIPTION_JSON="
# Python client methods with a different R name.
RENAMED_METHODS = {"_execute_crud_operation": "crud"}
# Members of the Python clients that the R clients do not have, with the cause.
EXCLUDED_METHODS = {
    "host": "R has a read-only field",
    "port": "R has a read-only field",
    "protocol": "R has a read-only field",
    "host_url": "R has a read-only field",
    "retry_policy": "R has a read-only field",
    "ssl_context": "the TLS settings replace it",
    "request": "private transport of R",
    "stream": "private transport of R",
    "get_headers": "private transport of R",
    "handle": "R has one method for each command",
    "get_client": "part of the Python framework",
    "apply_handler": "part of the Python framework",
    "register_policy": "part of the Python framework",
    "unregister_policy": "part of the Python framework",
    "register_route": "part of the Python framework",
    "unregister_route": "part of the Python framework",
    "get_route": "part of the Python framework",
    "register_generated_crud_route": "part of the Python framework",
    "create_generated_crud_route_handler": "part of the Python framework",
    "create_local_or_remote": "R cannot create a local Python application",
    "calculate_phylogenetic_tree_locally": "R clusters with single linkage only",
}
# Members of the Python models that the R models do not have, with the cause.
# A key is a member name, or "Class.member" for the member of one class.
EXCLUDED_MODEL_MEMBERS = {
    "model_post_init": "pydantic hook",
    "Model.get_id": "part of the Python framework",
    "Model.model_entity": "part of the Python framework",
    "Model.model_name": "part of the Python framework",
    "Filter.return_self": "identity helper of the filter methods",
    "BaseIdentifier.create_entity": "builds the ORM entity of the Python framework",
}
# Entries of the exception lists that apply to the source.
APPLIED_EXCEPTIONS: set[str] = set()
# Serializers of the models. Each one was examined: the R classes write the same
# JSON form. A new serializer stops the generator until it is examined too.
JSON_STRING_SERIALIZERS = {"Concept._serialize_props", "Seq._serialize_contigs"}
PLAIN_SERIALIZERS = {
    "BaseBatchForUpload._serialize_id_fields",
    "BaseSeq._serialize_seq_format",
    "Case._serialize_content",
    "Case._serialize_trace",
    "CaseType._serialize_props",
    "CaseTypeSetCategory._serialize_purpose",
    "Cohort._serialize_trace",
    "Col._serialize_tree_algorithm_codes",
    "Command._serialize_created_at",
    "Command._serialize_props",
    "ConceptRelation._serialize_relation",
    "ConceptSet._serialize_type",
    "ConceptSet._serialize_unit",
    "ContentMixin._serialize_format",
    "Contig._serialize_id",
    "GeneticDistanceProtocol._serialize_seqdb_seq_distance_type",
    "Locus._serialize_locus_type",
    "LocusCodeMap._serialize_locus_ids",
    "LocusSet._serialize_locus_ids",
    "LogItem._serialize_severity",
    "Permission._serialize_permission_type",
    "Protocol._serialize_int_enums",
    "Protocol._serialize_ref_seq_id",
    "QualityMixin._serialize_qc_result",
    "ReadSet._serialize_file_format",
    "ReadSetForUpload._serialize_id",
    "RefCol._serialize_col_type",
    "RefCol._serialize_unit",
    "RefDim._serialize_dim_type",
    "RegionRelation._serialize_relation",
    "Sample._serialize_trace",
    "SeqForUpload._serialize_id",
    "SeqProfile._serialize_seq_profile_type",
    "Specimen._serialize_trace",
    "Taxon._serialize_ancestor_taxon_ids",
    "TreeAlgorithm._serialize_code",
    "User._serialize_roles",
    "UserInvitation._serialize_roles",
}


def app_of(cls: type) -> str:
    parts = cls.__module__.split(".")
    return parts[1] if len(parts) > 1 and parts[1] in APPS else "common"


def rname(cls: type) -> str:
    return f"{app_of(cls)}_{cls.__name__}"


def is_value_enum(cls: object) -> bool:
    """Whether a class is an enumeration of strings or integers, not of sets."""
    return (
        isinstance(cls, type)
        and issubclass(cls, enum.Enum)
        and bool(list(cls))
        and all(isinstance(m.value, (str, int)) for m in cls)
    )


def format_class_of(cls: type) -> type | None:
    """Return the enumeration of a ContentMixin subclass, from its generic base."""
    for klass in cls.__mro__:
        for base in getattr(klass, "__orig_bases__", ()):
            if getattr(typing.get_origin(base), "__name__", "") == "ContentMixin":
                argument = typing.get_args(base)[0]
                if isinstance(argument, type):
                    return argument
    return None


def enum_description(cls: type[enum.Enum]) -> dict:
    members = list(cls)
    if all(isinstance(m.value, str) for m in members):
        return {"values": [m.value for m in members], "codes": None}
    return {"values": [m.name for m in members], "codes": [m.value for m in members]}


def enum_value(member: enum.Enum) -> str:
    return member.value if isinstance(member.value, str) else member.name


def subclasses(cls: type) -> set[type]:
    found = set()
    for sub in cls.__subclasses__():
        if sub.__module__.startswith("gen_epix"):
            found.add(sub)
        found |= subclasses(sub)
    return found


class Describer:
    """Collects the classes and enumerations that the field types refer to."""

    def __init__(self) -> None:
        self.models: dict[str, type] = {}
        self.commands: dict[str, type] = {}
        self.enums: dict[str, type] = {}
        from gen_epix.fastapp.model import Command, Model
        from gen_epix.filter import Filter

        self.command_base = Command
        self.model_base = Model
        self.filter_base = Filter

    def register(self, cls: type, registry: dict[str, type]) -> str:
        name = rname(cls)
        if registry.setdefault(name, cls) is not cls:
            raise SystemExit(f"Two classes get the R name {name}")
        return name

    def model(self, cls: type) -> str:
        known = rname(cls) in self.models
        name = self.register(cls, self.models)
        if not known:
            for field in cls.model_fields.values():
                self.type_of(field.annotation)
        return name

    def type_of(self, annotation: object) -> tuple[dict, bool]:
        """Return the R field type of an annotation and whether it allows None."""
        origin = typing.get_origin(annotation)
        args = typing.get_args(annotation)
        if origin is typing.Annotated:
            return self.type_of(args[0])
        if origin in (typing.Union, types.UnionType):
            optional = type(None) in args
            rest = [a for a in args if a is not type(None)]
            if len(rest) == 1:
                kind, inner_optional = self.type_of(rest[0])
                return kind, optional or inner_optional
            kinds = [self.type_of(a)[0] for a in rest]
            names = {k["kind"] for k in kinds}
            if names == {"model"}:
                return {"kind": "model", "classes": sorted({c for k in kinds for c in k["classes"]})}, optional
            if names <= {"integer", "number"}:
                return {"kind": "number"}, optional
            if names <= {"string", "uuid"}:
                return {"kind": "string"}, optional
            return {"kind": "any"}, optional
        if origin is typing.Literal:
            values = [enum_value(a) if isinstance(a, enum.Enum) else a for a in args]
            return {"kind": "literal", "values": values}, False
        if origin in (list, set, frozenset, collections.abc.Sequence, collections.abc.Iterable, collections.abc.Set):
            item, nullable = self.type_of(args[0]) if args else ({"kind": "any"}, False)
            is_set = origin in (set, frozenset, collections.abc.Set)
            return {"kind": "list", "item": item, "set": is_set, "nullable": nullable}, False
        if origin in (dict, collections.abc.Mapping):
            value = self.type_of(args[1])[0] if args else {"kind": "any"}
            return {"kind": "dict", "value": value}, False
        if origin is not None and isinstance(origin, type) and issubclass(origin, BaseModel):
            return self.type_of(origin)
        if isinstance(annotation, typing.TypeVar):
            if annotation.__bound__ is not None:
                return self.type_of(annotation.__bound__)
            if annotation.__constraints__:
                return self.type_of(typing.Union[annotation.__constraints__])
            return {"kind": "any"}, False
        if annotation is type(None):
            return {"kind": "any"}, True
        if not isinstance(annotation, type):
            return {"kind": "any"}, False
        simple = {bool: "logical", int: "integer", float: "number", Decimal: "number",
                  str: "string", uuid.UUID: "uuid", datetime: "datetime", date: "date", bytes: "bytes"}
        if annotation in simple:
            return {"kind": simple[annotation]}, False
        if issubclass(annotation, enum.Enum):
            if not is_value_enum(annotation):
                return {"kind": "any"}, False
            name = self.register(annotation, self.enums)
            return {"kind": "enum", "name": name, **enum_description(annotation)}, False
        if annotation is self.filter_base:
            classes = [self.model(c) for c in sorted(subclasses(annotation), key=lambda c: c.__name__)]
            return {"kind": "model", "classes": sorted(classes)}, False
        if issubclass(annotation, BaseModel) and annotation is not self.model_base:
            return {"kind": "model", "classes": [self.model(annotation)]}, False
        return {"kind": "any"}, False

    def default_of(self, field, kind: dict) -> object:
        """Return the R default of a field, or None for NULL."""
        if field.default_factory is not None:
            factory = field.default_factory
            if isinstance(factory, type) and issubclass(factory, BaseModel):
                return {"factory": "model", "class": self.model(factory)}
            if factory in (list, dict, set, frozenset, tuple):
                return {"factory": "empty"}
            first, second = factory(), factory()
            if isinstance(first, uuid.UUID) and first != second:
                return {"factory": "uuid"}
            if isinstance(first, datetime):
                return {"factory": "now"}
            return self.static_default(first, kind)
        return self.static_default(field.default, kind)

    def static_default(self, value: object, kind: dict) -> object:
        if value is None or value is Ellipsis:
            return None
        if isinstance(value, enum.Enum):
            return enum_value(value)
        if isinstance(value, uuid.UUID):
            return str(value)
        if isinstance(value, (bool, int, float, str)):
            return value
        if isinstance(value, (list, set, frozenset, tuple, dict)):
            if not value:
                return {"factory": "empty"}
            if isinstance(value, dict):
                return None
            items = [self.static_default(x, kind) for x in value]
            return sorted(items) if isinstance(value, (set, frozenset)) else items
        if isinstance(value, BaseModel):
            return {"factory": "model", "class": self.model(type(value))}
        return None

    def fields_of(self, cls: type) -> list[dict]:
        serializers = cls.__pydantic_decorators__.field_serializers
        json_string_fields = set()
        for decorator in serializers.values():
            if decorator.func.__qualname__ in JSON_STRING_SERIALIZERS:
                json_string_fields |= set(decorator.info.fields)
        fields = []
        for name, field in cls.model_fields.items():
            if name == "user" and issubclass(cls, self.command_base):
                continue
            kind, optional = self.type_of(field.annotation)
            required = field.is_required()
            annotation = field.annotation
            if isinstance(annotation, typing.TypeVar) and name == "format":
                # ContentMixin subclasses name their format enumeration here.
                format_class = format_class_of(cls)
                if format_class is not None:
                    kind, optional = self.type_of(format_class)
            default = None if required else self.default_of(field, kind)
            description = {
                "name": name,
                "type": kind,
                "optional": optional or (not required and default is None),
                "required": required,
                "default": default,
                "json_string": name in json_string_fields,
                "description": field.description,
            }
            for meta in field.metadata:
                for key in ("ge", "gt", "le", "lt"):
                    if isinstance(meta, getattr(annotated_types, key.capitalize())):
                        description[key] = getattr(meta, key)
                if isinstance(meta, annotated_types.MinLen):
                    description["min_length"] = meta.min_length
                if isinstance(meta, annotated_types.MaxLen):
                    description["max_length"] = meta.max_length
            fields.append(description)
        return fields


def check_serializers(classes: list[type]) -> None:
    unknown = set()
    for cls in classes:
        decorators = cls.__pydantic_decorators__
        for group in (decorators.field_serializers, decorators.model_serializers):
            unknown |= {d.func.__qualname__ for d in group.values()}
    unknown -= PLAIN_SERIALIZERS | JSON_STRING_SERIALIZERS
    if unknown:
        raise SystemExit(f"Examine these new serializers in api_probe.py: {sorted(unknown)}")


def model_members(cls: type) -> list[dict]:
    """Return the methods and computed fields that the R model has to offer."""
    decorators = cls.__pydantic_decorators__
    hidden: set[str] = set()
    for group in (
        decorators.field_validators,
        decorators.model_validators,
        decorators.field_serializers,
        decorators.model_serializers,
        decorators.validators,
        decorators.root_validators,
    ):
        hidden |= set(group)
    members: dict[str, dict] = {}
    for klass in cls.__mro__:
        if not klass.__module__.startswith("gen_epix"):
            continue
        for name, member in vars(klass).items():
            if name.startswith("_") or name in hidden or name in members:
                continue
            func = member
            if name in cls.model_computed_fields:
                kind, func = "computed", cls.model_computed_fields[name].wrapped_property
            elif isinstance(member, (classmethod, staticmethod)):
                kind, func = type(member).__name__, member.__func__
            elif isinstance(member, property):
                kind = "property"
            elif inspect.isfunction(member):
                kind = "method"
            else:
                continue
            excluded = [k for k in (name, f"{klass.__name__}.{name}") if k in EXCLUDED_MODEL_MEMBERS]
            if excluded:
                APPLIED_EXCEPTIONS.update(excluded)
                continue
            if isinstance(func, property):
                func = func.fget
            members[name] = {"name": name, "kind": kind, "owner": klass.__name__, "doc": inspect.getdoc(func)}
    return [members[name] for name in sorted(members)]


def class_constants(cls: type, describer: Describer) -> dict:
    """Return the class constants that the hand-written R methods use."""
    constants: dict = {}
    for name in ("COMPLETED_CODE", "COMPLETED_MESSAGE", "PARENTS_FOR_UPLOAD_FIELD_NAME", "PARENT_FIELD_NAME"):
        value = getattr(cls, name, None)
        if isinstance(value, str):
            constants[name] = value
    for name in ("PARENT_FOR_UPLOAD_CLASS", "BATCH_FOR_UPLOAD_CLASS"):
        value = getattr(cls, name, None)
        if isinstance(value, type):
            constants[name] = describer.model(value)
    children = getattr(cls, "CHILDREN_FIELD_NAME_MAP", None)
    if children:
        for_upload = cls.CHILD_FOR_UPLOAD_CLASS_MAP
        constants["CHILDREN_FIELD_NAME_MAP"] = {describer.model(k): v for k, v in children.items()}
        constants["CHILD_FIELD_NAMES"] = list(children.values())
        constants["CHILD_FOR_UPLOAD_CLASS_MAP"] = {
            describer.model(k): describer.model(v) for k, v in for_upload.items()
        }
        constants["CHILD_ID_FIELD_MAP"] = {
            describer.model(v): v.ENTITY.get_id_field_name() for v in for_upload.values()
        }
        constants["CHILD_INTRA_PARENT_LINKS_MAP"] = {
            describer.model(k): {field: describer.model(target) for field, target in links}
            for k, links in cls.CHILD_INTRA_PARENT_LINKS_MAP.items()
        }
        constants["CHILD_ORDER"] = [describer.model(c) for c in cls.get_child_order()]
    return constants


def client_methods(client: type, describer: Describer) -> list[dict]:
    methods = []
    for name, member in vars(client).items():
        if name in EXCLUDED_METHODS or name in RENAMED_METHODS:
            APPLIED_EXCEPTIONS.add(name)
        if name.startswith("_") and name not in RENAMED_METHODS:
            continue
        if name in EXCLUDED_METHODS:
            continue
        func = member.fget if isinstance(member, property) else getattr(member, "__func__", member)
        if not inspect.isfunction(func):
            continue
        signature = inspect.signature(func)
        commands = []
        if "cmd" in signature.parameters:
            annotation = signature.parameters["cmd"].annotation
            for command in typing.get_args(annotation) or (annotation,):
                if isinstance(command, type) and name != "_execute_crud_operation":
                    commands.append(describer.register(command, describer.commands))
        methods.append(
            {
                "python_name": name,
                "r_name": RENAMED_METHODS.get(name, name),
                "parameters": [p for p in signature.parameters if p not in ("self", "cls")],
                "commands": commands,
                "doc": inspect.getdoc(func),
            }
        )
    return methods


def app_client_classes(client: type) -> list[type]:
    """Return the application client classes of a client, without the framework."""
    return [c for c in client.__mro__ if c.__module__.endswith("services.client")]


def client_catalog(app: str, client: type, domain) -> dict:
    """Return the CRUD routes, ID fields and default timeouts of a client."""
    from gen_epix.fastapp.enum import HttpProtocol

    args = [domain] if app == "commondb" else []
    instance = client(*args, host="host", port=1, protocol=HttpProtocol.HTTP)
    prefix = f"http://host:1{client.DEFAULT_ROUTE_PREFIX}"
    routes = {}
    for command_class in domain.crud_commands:
        # The client has no public accessor for a route without a command object.
        route = instance._routes[command_class]
        if not route.startswith(prefix):
            raise SystemExit(f"Unexpected route of {command_class.__name__}: {route}")
        routes[rname(command_class)] = {
            "path": route[len(prefix):],
            "id_field": command_class.MODEL_CLASS.ENTITY.id_field_name,
        }
    timeouts = {c.__name__: t for c, t in client.DEFAULT_HTTP_TIMEOUTS.items()}
    return {"routes": routes, "timeouts": timeouts}


def namespace(app: str, kind: str, classes: set[type]) -> dict[str, str]:
    """Map Python names to R names for one application.

    For two classes with one name, the class that ``gen_epix.<app>.domain.<kind>``
    exports wins, then the class of the application.
    """
    module = importlib.import_module(f"gen_epix.{app}.domain.{kind}")

    def priority(cls: type) -> tuple:
        return (getattr(module, cls.__name__, None) is cls, app_of(cls) == app, rname(cls))

    return {cls.__name__: rname(cls) for cls in sorted(classes, key=priority)}


def main() -> None:
    describer = Describer()
    clients = {"BaseClient": importlib.import_module("gen_epix.fastapp.client").Client}
    app_commands: dict[str, set[type]] = {}
    app_models: dict[str, set[type]] = {}
    app_crud: dict[str, set[type]] = {}
    catalog = {}
    for app in APPS:
        domain = importlib.import_module(f"gen_epix.{app}.domain").DOMAIN
        client = getattr(
            importlib.import_module(f"gen_epix.{app}.services.client"),
            app.capitalize() + "Client",
        )
        clients[client.__name__] = client
        catalog[app] = client_catalog(app, client, domain)
        app_crud[app] = set(domain.crud_commands)
        commands: set[type] = set()
        for klass in app_client_classes(client):
            commands |= set(vars(klass).get("ROUTE_MAP", {}))
            for name, method in vars(klass).items():
                if name.startswith("_") or not inspect.isfunction(method):
                    continue
                signature = inspect.signature(method)
                if "cmd" in signature.parameters:
                    annotation = signature.parameters["cmd"].annotation
                    commands |= {c for c in typing.get_args(annotation) or (annotation,) if isinstance(c, type)}
        app_commands[app] = commands

    methods = {name: client_methods(cls, describer) for name, cls in clients.items()}

    # Models reachable from the clients of each application.
    for app in APPS:
        reachable = Describer()
        client = clients[app.capitalize() + "Client"]
        for command_class in app_crud[app]:
            reachable.model(command_class.MODEL_CLASS)
        for command_class in app_commands[app]:
            for name, field in command_class.model_fields.items():
                if name != "user":
                    reachable.type_of(field.annotation)
        for klass in app_client_classes(client):
            for name, method in vars(klass).items():
                if not name.startswith("_") and inspect.isfunction(method):
                    signature = inspect.signature(method)
                    if "cmd" in signature.parameters:
                        reachable.type_of(signature.return_annotation)
        reachable.type_of(describer.filter_base)
        app_models[app] = set(reachable.models.values())

    for classes in app_models.values():
        for cls in classes:
            describer.model(cls)
    for app in APPS:
        for command_class in app_commands[app] | app_crud[app]:
            describer.register(command_class, describer.commands)
    for command_class in list(describer.commands.values()):
        for name, field in command_class.model_fields.items():
            if name != "user":
                describer.type_of(field.annotation)

    constants: dict[str, dict] = {}
    while len(constants) < len(describer.models):
        for name, cls in list(describer.models.items()):
            if name not in constants:
                constants[name] = class_constants(cls, describer)

    classes = []
    for name, cls in sorted(describer.models.items()):
        classes.append({"kind": "model", "rname": name, "name": cls.__name__, "app": app_of(cls),
                        "doc": inspect.getdoc(cls), "fields": describer.fields_of(cls),
                        "members": model_members(cls), "constants": constants[name]})
    crud_commands = set().union(*app_crud.values())
    for name, cls in sorted(describer.commands.items()):
        entry = {"kind": "command", "rname": name, "name": cls.__name__, "app": app_of(cls),
                 "doc": inspect.getdoc(cls), "fields": describer.fields_of(cls)}
        if cls in crud_commands:
            entry["kind"] = "crud_command"
            entry["model"] = describer.model(cls.MODEL_CLASS)
        classes.append(entry)
    check_serializers(list(describer.models.values()) + list(describer.commands.values()))

    # Enumerations by application, as the Python enum modules export them.
    app_enums = {}
    for app in APPS:
        names = set()
        for cls in list(app_models[app]) + list(app_commands[app] | app_crud[app]):
            for field in cls.model_fields.values():
                stack = [field.annotation]
                while stack:
                    annotation = stack.pop()
                    stack.extend(typing.get_args(annotation))
                    if is_value_enum(annotation):
                        names.add(describer.register(annotation, describer.enums))
        module = importlib.import_module(f"gen_epix.{app}.domain.enum")
        for value in vars(module).values():
            if is_value_enum(value) and value.__module__.startswith("gen_epix"):
                names.add(describer.register(value, describer.enums))
        app_enums[app] = sorted(names)

    enums = [
        {"rname": name, "name": cls.__name__, "app": app_of(cls), "doc": cls.__doc__ and inspect.getdoc(cls),
         "members": [m.name for m in cls], **enum_description(cls)}
        for name, cls in sorted(describer.enums.items())
    ]
    namespaces = {
        app: {
            "model": namespace(app, "model", app_models[app]),
            "command": namespace(app, "command", app_commands[app] | app_crud[app]),
            "enum": namespace(app, "enum", {describer.enums[e] for e in app_enums[app]}),
        }
        for app in APPS
    }
    exceptions = {*EXCLUDED_METHODS, *RENAMED_METHODS, *EXCLUDED_MODEL_MEMBERS}
    description = {
        "classes": classes,
        "enums": enums,
        "namespaces": namespaces,
        "clients": methods,
        "catalog": catalog,
        "excluded_methods": EXCLUDED_METHODS,
        "renamed_methods": RENAMED_METHODS,
        "unused_exceptions": sorted(exceptions - APPLIED_EXCEPTIONS),
    }
    print(MARKER + json.dumps(description, sort_keys=True, default=str))


if __name__ == "__main__":
    sys.exit(main())
