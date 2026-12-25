"""
Store cumulative token breakdowns when reported by Codex.
"""

import sqlalchemy as sa
from alembic import op

revision = "0008_token_usage"
down_revision = "0007_chat_pins"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.add_column("chats", sa.Column("token_usage", sa.JSON, nullable=True))


def downgrade() -> None:
    op.drop_column("chats", "token_usage")
